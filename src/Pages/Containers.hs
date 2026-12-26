-- | The Containers page: every running container, whatever the runtime.
--
-- Modelled on Datadog's Containers Explorer, which deliberately puts Kubernetes and Docker
-- containers in one table and makes the runtime a facet rather than a separate page. Datadog
-- has no Swarm view at all — Swarm is tags on the generic container list — so a single list is
-- the faithful shape, not a compromise.
--
-- One bounded query feeds the table, its facet menus and its counts; filtering and faceting
-- happen here in Haskell over that result. That keeps the store doing exactly one short-window
-- read per page view, which matters because wide aggregates over @otel_metrics@ are the query
-- shape that has repeatedly OOM-killed TimeFusion.
module Pages.Containers (containersGetH, containerDetailGetH, ContainersGet (..), ContainerVM (..), ContainerFilters (..), applyFilters, matchesAny, matchesFilter, mkWindow, mkWindowOr, windowed, infraSnapshot, snapshotBody, snapshotKey, infrastructureBW, pctText, runtimeLabel, formatBytes, coresText, utilizationClass, freshnessLabel, emDash_, readyBadge_, kqlFilter, nodeField, clusterField) where

import Data.Cache qualified as Cache
import Data.Default (def)
import Data.Map.Strict qualified as Map
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Time (NominalDiffTime, diffUTCTime)
import Data.Vector qualified as V
import Effectful (Eff, (:>))
import Effectful.Reader.Static qualified as Reader
import Effectful.Time qualified as Time
import Lucid
import Models.Projects.Projects qualified as Projects
import Models.Telemetry.Containers (ContainerRow (..), ContainerSnapshotKey, Runtime (..), Scope (..), containersInWindowCached, cpuPctOfLimit, freshnessWindow, memPctOfLimit, runtimeOf)
import Pages.BodyWrapper (BWConfig (..), PageCtx (..), mkPageCtx)
import Pages.Components (BadgeColor (..), Deferred (..), EmptyStateAction (..), EmptyStateCfg (..), RefreshingDeferred (..), callout_, detailSection_, emDash_, emptyState_, entityDrawer_, entityHeader_, factGrid_, infrastructureNavTabs_, metaChip_, pivotLinks_, tableSkeleton_, withDeferredBody)
import Pkg.Components.Table (Column, Features (..), Table (..), ZeroState (..), col, countedFilter, facetActions, headerHint_, inventoryTable, withAttrs, withColHeaderExtra)
import Pkg.Components.TimePicker qualified as TimePicker
import Pkg.Components.Widget qualified as Widget
import Relude
import System.Config (AuthContext (..))
import System.Types (ATAuthCtx, RespHeaders, addRespHeaders)
import Utils (drawerRowAttrs_, faSprite_, formatBytes, formatFixedCommas, kqlQuoted, nonEmptyT, showFFloat')
import Web.Links


-- | A row plus the project it belongs to, so column renderers can build pivot links without
-- every one of them taking the id as a second argument.
data ContainerVM = ContainerVM
  { pid :: Projects.ProjectId
  , window :: TimePicker.TimeWindow
  , row :: ContainerRow
  , identity :: [(Text, Text)]
  -- ^ The pod, namespace, node or cluster that tells this row apart from listed containers sharing its name.
  }


-- | The four facets, exactly as they arrive from the query string. Single-select: one
-- namespace, one node, one image, one runtime at a time. Datadog allows multi-select here;
-- one value per facet is the honest v1 and keeps the handler signature readable.
data ContainerFilters = ContainerFilters
  { runtime :: Maybe Text
  , namespace :: Maybe Text
  , node :: Maybe Text
  , image :: Maybe Text
  , cluster :: Maybe Text
  }
  deriving stock (Eq, Show)


runtimeLabel :: Runtime -> Text
runtimeLabel = \case Kubernetes -> "kubernetes"; Docker -> "docker"; Host -> "host"


-- | Narrow the list to the selected facets. An absent or empty facet matches everything, so
-- clearing a filter is just dropping the query parameter.
--
-- >>> let r n ns = (emptyRow n) {namespace = ns, podName = Just "p"}
-- >>> let rows = V.fromList [r "a" (Just "default"), r "b" (Just "kube-system")]
-- >>> V.map (.containerName) $ applyFilters (nsFilter (Just "default")) rows
-- ["a"]
-- >>> V.map (.containerName) $ applyFilters noFilters rows
-- ["a","b"]
-- >>> V.map (.containerName) $ applyFilters (nsFilter (Just "")) rows
-- ["a","b"]
applyFilters :: ContainerFilters -> V.Vector ContainerRow -> V.Vector ContainerRow
applyFilters f = V.filter \r ->
  and
    [ matchesFilter f.runtime (Just $ runtimeLabel $ runtimeOf r)
    , matchesFilter f.namespace r.namespace
    , matchesFilter f.node r.nodeName
    , matchesFilter f.image r.image
    , matchesFilter f.cluster r.cluster
    ]


-- | An absent or empty selection matches every row; otherwise the row has to carry the value.
-- Every infrastructure facet goes through here, so "All" means the same thing on all of them.
matchesAny :: Maybe Text -> [Text] -> Bool
matchesAny selected values = maybe True (\v -> T.null v || v `elem` values) selected


matchesFilter :: Maybe Text -> Maybe Text -> Bool
matchesFilter selected = matchesAny selected . maybeToList


mkWindow :: Time.Time :> es => Maybe Text -> Maybe Text -> Maybe Text -> Eff es TimePicker.TimeWindow
mkWindow fromParam toParam sinceParam = (\now -> TimePicker.mkTimeWindow now fromParam toParam sinceParam) <$> Time.currentTime


-- | 'mkWindow' opening on @fallback@ rather than the app-wide five minutes. The refreshing shell
-- resends an unset picker as @since=&from=&to=@, so blanks count as absent.
mkWindowOr :: Time.Time :> es => Text -> Maybe Text -> Maybe Text -> Maybe Text -> Eff es TimePicker.TimeWindow
mkWindowOr fallback fromP toP sinceP = mkWindow fromP toP $ nonEmptyT sinceP <|> (fallback <$ guard (all (isNothing . nonEmptyT) [fromP, toP]))


-- | The one cached snapshot every infrastructure view is a projection of.
infraSnapshot :: Projects.ProjectId -> TimePicker.TimeWindow -> ATAuthCtx (V.Vector ContainerRow)
infraSnapshot pid window = do
  appCtx <- Reader.ask @AuthContext
  containersInWindowCached appCtx.infrastructureCache (snapshotKey pid window) (TimePicker.cacheTtl window) pid window.fromTime window.toTime


snapshotKey :: Projects.ProjectId -> TimePicker.TimeWindow -> ContainerSnapshotKey
snapshotKey pid window = (pid, window.fromQuery, window.toQuery, window.sinceQuery)


-- | 'withDeferredBody' over the snapshot, except that a view opened while another view's snapshot is
-- still cached answers at once: switching tabs then never shows a skeleton.
snapshotBody :: Projects.ProjectId -> TimePicker.TimeWindow -> Maybe Text -> Text -> Text -> Html () -> (V.Vector ContainerRow -> a) -> ATAuthCtx (Deferred a)
snapshotBody pid window deferredM containerId url skeleton render = do
  appCtx <- Reader.ask @AuthContext
  cached <- liftIO $ Cache.lookup appCtx.infrastructureCache $ snapshotKey pid window
  withDeferredBody (deferredM <|> "1" <$ cached) containerId url skeleton $ render <$> infraSnapshot pid window


infrastructureBW :: Projects.ProjectId -> Text -> TimePicker.TimeWindow -> BWConfig -> BWConfig
infrastructureBW pid title window bw =
  bw
    { prePageTitle = Nothing
    , pageTitle = "Infrastructure"
    , menuItem = Just "Infrastructure"
    , navTabs = Just $ infrastructureNavTabs_ pid title window.fromQuery window.toQuery window.sinceQuery
    , pageActions = Just $ div_ [class_ "inline-flex items-center gap-2", data_ "default-window" "5M"] do
        TimePicker.liveDataControls_ Nothing window.currentRange Nothing TimePicker.RefreshOnly
    , serviceOptions = V.empty
    }


-- | A 0–1 ratio as a whole-number percentage. Every table cell, fact grid, and tooltip
-- formats usage through this, so the same number never renders two ways.
pctText :: Double -> Text
pctText value = showFFloat' 0 (value * 100) <> "%"


containersGetH :: Projects.ProjectId -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> ATAuthCtx (RespHeaders ContainersGet)
containersGetH pid runtimeM namespaceM nodeM imageM clusterM fromParam toParam sinceParam deferredM = do
  (_, _, bw) <- mkPageCtx pid
  window <- mkWindow fromParam toParam sinceParam
  let filters = ContainerFilters runtimeM namespaceM nodeM imageM clusterM
      deferredUrl = windowed window ((urls.traces pid).infrastructureContainersGetH runtimeM namespaceM nodeM imageM clusterM) (Just "1")
  body <- snapshotBody pid window deferredM "containersContainer" deferredUrl (tableSkeleton_ 10) \allRows ->
    let
      -- Busiest first: during an incident the container burning CPU is the one you came for.
      rows = sortOn (Down . (.cpuCores)) $ V.toList $ applyFilters filters allRows
      -- Facet values come from the unfiltered result, so choosing a namespace never empties
      -- the node or image menus — the way a facet bar is expected to behave.
      menu label param selected fromRow = countedFilter label param selected (maybeToList . fromRow) allRows
      place r = [("Pod", r.podName), ("Namespace", r.namespace), ("Node / host", r.nodeName), ("Cluster", r.cluster)] :: [(Text, Maybe Text)]
      values = Map.fromListWith (<>) [((r.containerName, label), one v) | r <- rows, (label, v) <- place r]
      distinct r = [(label, v) | (label, Just v) <- place r, maybe False ((> 1) . S.size) $ Map.lookup (r.containerName, label) values]
      table = inventoryTable "containers" deferredUrl
     in
      table
        { columns = containerColumns allRows
        , rows = V.fromList [ContainerVM pid window r (distinct r) | r <- rows]
        , features =
            table.features
              { rowAttrs = Just $ drawerRowAttrs_ . detailUrl
              , facets =
                  Just
                    $ facetActions
                      (windowed window ((urls.traces pid).infrastructureContainersGetH Nothing Nothing Nothing Nothing Nothing) Nothing)
                      "containersContainer"
                      [ menu "Runtime" "runtime" filters.runtime (Just . runtimeLabel . runtimeOf)
                      , -- Falls back to k8s.cluster.uid, so the menu is populated even
                        -- before a collector sets the human-readable cluster name.
                        menu "Cluster" "cluster" filters.cluster (.cluster)
                      , menu "Namespace" "namespace" filters.namespace (.namespace)
                      , menu "Node" "node" filters.node (.nodeName)
                      , menu "Image" "image" filters.image (.image)
                      ]
              , resultSummary = Just $ "Showing " <> show (length rows) <> " of " <> show (V.length allRows) <> " containers reporting in the final " <> freshnessLabel window <> " of this range"
              , zeroState =
                  Just
                    ZeroState
                      { icon = "cube"
                      , title = "No containers reporting"
                      , description = "Point an OpenTelemetry Collector with the kubeletstats, k8s_cluster or docker_stats receivers at this project and your containers appear here."
                      , action = ESLink "https://monoscopehq.com/docs/sdks/infrastructure/kubernetes" "Collector setup guide"
                      }
              }
        }
  addRespHeaders $ ContainersPage $ PageCtx (infrastructureBW pid "Containers" window bw) body
  where
    -- A column no container reports (pods and readiness under Docker) is dropped, so its width goes to the name.
    containerColumns :: V.Vector ContainerRow -> [Column ContainerVM]
    containerColumns inventory =
      [ column
      | (True, column) <-
          [ (True, col "Container" renderNameCol & withAttrs [class_ "w-full max-w-0 min-w-64 overflow-hidden max-md:min-w-0"])
          , (has (.podName), col "Pod" (textCell (.podName)) & withAttrs [class_ "w-64 max-w-64 overflow-hidden max-[1800px]:hidden"])
          , (has (.namespace), col "Namespace" (textCell (.namespace)) & withAttrs [class_ "w-32 max-w-32 overflow-hidden max-[1800px]:hidden"])
          , (has (.nodeName), col "Node" (textCell (.nodeName)) & withAttrs [class_ "w-36 max-w-36 overflow-hidden max-[1400px]:hidden"])
          , (True, col "CPU cores" (numCell (showFFloat' 3) (.cpuCores)) & withAttrs [class_ "w-20 text-right"])
          , (has cpuPctOfLimit, col "CPU limit" (pctCell "CPU limit used" cpuPctOfLimit) & withColHeaderExtra (headerHint_ "Share of the CPU limit in use") & withAttrs [class_ "min-w-28 max-md:hidden"])
          , (True, col "Memory" (numCell formatBytes (.memBytes)) & withAttrs [class_ "w-24 text-right max-md:hidden"])
          , (has memPctOfLimit, col "Memory limit" (pctCell "Memory limit used" memPctOfLimit) & withColHeaderExtra (headerHint_ "Share of the memory limit in use") & withAttrs [class_ "min-w-28 max-md:hidden"])
          ,
            ( has (.restarts)
            , col "Restarts" (numCell (formatFixedCommas (Just 0)) (.restarts))
                & withColHeaderExtra (headerHint_ "Latest cumulative restart count reported within the selected time range. This is not the number of restarts during the range.")
                & withAttrs [class_ "w-20 text-right max-md:hidden"]
            )
          , (has (.ready), col "Ready" (readyCell . (.row)) & withAttrs [class_ "w-16 max-md:hidden"])
          ]
      ]
      where
        has :: (ContainerRow -> Maybe a) -> Bool
        has f = any (isJust . f) inventory

    -- A cell is its accessor plus how to draw a present value; absence is always the em dash.
    cell :: (ContainerRow -> Maybe a) -> (a -> Html ()) -> ContainerVM -> Html ()
    cell f render vm = maybe emDash_ render (f vm.row)

    textCell :: (ContainerRow -> Maybe Text) -> ContainerVM -> Html ()
    textCell f = cell f \v -> span_ [class_ "truncate block text-textWeak", data_ "tippy-content" v] $ toHtml v

    numCell :: (Double -> Text) -> (ContainerRow -> Maybe Double) -> ContainerVM -> Html ()
    numCell fmt f = cell f (span_ [class_ "whitespace-nowrap text-textStrong tabular-nums"] . toHtml . fmt)

    -- Percentage plus a bar. The bar is the second, non-colour signal the design principles
    -- require: at a glance you read fullness from length even where colour is unavailable.
    pctCell :: Text -> (ContainerRow -> Maybe Double) -> ContainerVM -> Html ()
    pctCell label f = cell f \frac ->
      let value = pctText frac
       in div_ [class_ "flex items-center gap-1.5", data_ "tippy-content" $ label <> ": " <> value] do
            span_ [class_ "tabular-nums text-textStrong w-10 text-right shrink-0"] $ toHtml value
            div_ [class_ "h-1.5 grow rounded-full bg-fillWeak overflow-hidden"]
              -- Length is the non-colour cue. Hue adds the operational threshold.
              $ div_ [class_ $ "h-full rounded-full " <> utilizationClass (Just frac), style_ $ "width:" <> pctText (min 1 frac)] mempty

    renderNameCol :: ContainerVM -> Html ()
    renderNameCol vm = div_ [class_ "flex flex-col gap-0.5 min-w-0 overflow-hidden"] do
      div_ [class_ "flex items-center gap-2 min-w-0"] do
        span_ [class_ "tooltip tooltip-right shrink-0 inline-flex", term "data-tip" $ "Runtime: " <> runtimeLabel (runtimeOf vm.row)]
          $ runtimeIcon_ vm.row "w-3.5 h-3.5 fill-iconNeutral"
        span_ [class_ "min-w-0 truncate font-medium text-textStrong", data_ "tippy-content" $ "Container: " <> vm.row.containerName] $ toHtml vm.row.containerName
        span_ [class_ "hidden max-md:inline-flex"] $ readyCell vm.row
      div_ [class_ "flex items-center gap-2 min-w-0 overflow-hidden text-xs text-textWeak max-md:flex-wrap"] do
        whenJust vm.row.image \img ->
          let image = shortImage img <> maybe "" (":" <>) vm.row.imageTag
           in span_ [class_ $ "min-w-0 truncate" <> bool "" " max-[1800px]:hidden" (isJust vm.row.workload), data_ "tippy-content" $ "Image: " <> image] $ toHtml image
        -- The badge is a flex box, so the ellipsis has to live on an inner block or the name clips at its start.
        -- Below 1800px the badge takes the image's place; the namespace stays in its tooltip and the facets.
        whenJust vm.row.workload \workload -> span_ [class_ "badge badge-xs badge-ghost min-w-0 max-w-full truncate min-[1800px]:ms-auto min-[1800px]:max-w-[55%]", data_ "tippy-content" $ "Workload: " <> foldMap (<> "/") vm.row.namespace <> workload] $ span_ [class_ "min-w-0 truncate"] do
          toHtml workload
      -- Where the Pod and Namespace columns are hidden, a repeated name keeps its identity on the row.
      unless (null vm.identity)
        $ div_ [class_ "hidden max-[1800px]:flex flex-wrap gap-x-3 gap-y-0.5 text-xs leading-normal text-textWeak"]
        -- The Node column appears at 1400px, so the node gives way there rather than show twice.
        $ forM_ vm.identity \(label, v) -> let t = label <> ": " <> v in span_ [class_ $ "min-w-0 max-w-full truncate" <> bool "" " min-[1400px]:hidden" (label == "Node / host"), data_ "tippy-content" t] $ toHtml t

    -- The drawer reads the window the row was rendered from, so it shows the same numbers the
    -- row does and hits the same cached snapshot the list already fetched.
    detailUrl :: ContainerVM -> Text
    detailUrl vm =
      windowed vm.window ((urls.traces vm.pid).infrastructureContainerDetailGetH (Just vm.row.containerName) vm.row.podName (Just vm.row.scope) vm.row.cluster vm.row.namespace vm.row.nodeName)


newtype ContainersGet = ContainersPage (PageCtx (Deferred (Table ContainerVM)))
  deriving (ToHtml) via (PageCtx (RefreshingDeferred (Table ContainerVM)))


readyCell :: ContainerRow -> Html ()
readyCell row = maybe emDash_ (readyBadge_ . (> 0)) row.ready


-- | Ready is the expected state, so it reads as text with a dot; only the exception gets a filled badge.
readyBadge_ :: Bool -> Html ()
readyBadge_ True = span_ [class_ "inline-flex items-center gap-1.5 whitespace-nowrap text-textStrong", data_ "tippy-content" "Latest reported readiness: Ready"] $ span_ [class_ "h-1.5 w-1.5 rounded-full bg-fillSuccess-strong", term "aria-hidden" "true"] mempty >> "Ready"
readyBadge_ False = span_ [class_ "badge badge-sm badge-error whitespace-nowrap", data_ "tippy-content" "Latest reported readiness: Not ready"] "Not ready"


-- | One utilization scale for every infrastructure bar and the host map legend.
utilizationClass :: Maybe Double -> Text
utilizationClass = \case
  Nothing -> "bg-fillNeutral-strong"
  Just value | value < 0.6 -> "bg-fillSuccess-strong"
  Just value | value < 0.85 -> "bg-fillWarning-strong"
  Just _ -> "bg-fillError-strong"


coresText :: Double -> Text
coresText value = showFFloat' 3 value <> " cores"


-- | How far back the snapshot actually looked: 'freshnessWindow', or the whole range when that is shorter.
freshnessLabel :: TimePicker.TimeWindow -> Text
freshnessLabel window =
  let effectiveDuration = min freshnessWindow $ diffUTCTime window.toTime window.fromTime
      (minutes, fraction) = properFraction (effectiveDuration / 60) :: (Integer, NominalDiffTime)
   in if fraction == 0 then show minutes <> "m" else show effectiveDuration


runtimeIcon_ :: ContainerRow -> Text -> Html ()
runtimeIcon_ r = faSprite_ (case runtimeOf r of Kubernetes -> "cube"; Docker -> "layer-group"; Host -> "server") "solid"


-- | Datadog's @short_image@: the last path segment, which is the lowest-cardinality useful
-- image identity and the reason its scatter plot groups on it by default.
--
-- >>> shortImage "ghcr.io/open-telemetry/demo"
-- "demo"
-- >>> shortImage "redis"
-- "redis"
shortImage :: Text -> Text
shortImage = T.takeWhileEnd (/= '/')


-- | The drawer for one container. It reuses the list query rather than adding a second one:
-- the window is short and the result already carries every field the panel shows.
containerDetailGetH :: Projects.ProjectId -> Maybe Text -> Maybe Text -> Maybe Scope -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> ATAuthCtx (RespHeaders (Html ()))
containerDetailGetH pid containerM podM scopeM clusterM namespaceM nodeM fromParam toParam sinceParam = do
  _ <- Projects.sessionAndProject pid
  window <- mkWindow fromParam toParam sinceParam
  rows <- infraSnapshot pid window
  -- Generated links identify missing metadata exactly; legacy name/pod links must be unique.
  let found = V.filter (\r -> Just r.containerName == containerM && r.podName == podM && maybe True (\scope -> (r.scope, r.cluster, r.namespace, r.nodeName) == (scope, clusterM, namespaceM, nodeM)) scopeM) rows
  addRespHeaders $ case V.toList found of
    [r] -> containerDetail_ window r
    [] -> emptyState_ def{icon = Just "cube", action = ESNone} "This container is no longer reporting." ""
    _ -> emptyState_ def{icon = Just "cube", action = ESLink (windowed window ((urls.traces pid).infrastructureContainersGetH Nothing Nothing Nothing Nothing Nothing) Nothing) "View containers"} "Several containers match this link." "Select a container from the list to view its metrics."
  where
    containerDetail_ :: TimePicker.TimeWindow -> ContainerRow -> Html ()
    containerDetail_ window r = entityDrawer_
      ( entityHeader_ (runtimeIcon_ r "h-4 w-4 text-iconNeutral") r.containerName (readyCell r) do
          whenJust r.image \image -> span_ [class_ "basis-full break-all text-xs text-textWeak"] $ toHtml $ image <> maybe "" (":" <>) r.imageTag
          forM_ metadata $ uncurry metaChip_
      )
      Nothing
      do
        detailSection_ [] "Container summary" (span_ [class_ "text-xs text-textWeak"] $ toHtml $ "Signal coverage " <> show availableSignals <> "/4") do
          factGrid_
            "grid-cols-4 max-sm:grid-cols-2"
            [ ("CPU used", dash $ coresText <$> r.cpuCores)
            , ("CPU / limit", pct $ cpuPctOfLimit r)
            , ("Memory used", dash $ formatBytes <$> r.memBytes)
            , ("Memory / limit", pct $ memPctOfLimit r)
            ]
          when (availableSignals < 4) $ callout_ BrandBadge Nothing "Usage or limit telemetry is missing in this time range. A dash means the collector did not report that signal; it is never treated as zero."
        detailSection_ [] "Requests and limits" pass
          $ factGrid_
            "grid-cols-4 max-sm:grid-cols-2"
            [ ("CPU request (cores)", dash $ showFFloat' 3 <$> r.cpuRequest)
            , ("CPU limit (cores)", dash $ showFFloat' 3 <$> r.cpuLimit)
            , ("Memory request", dash $ formatBytes <$> r.memRequest)
            , ("Memory limit", dash $ formatBytes <$> r.memLimit)
            ]
        detailSection_ [] "Metrics" pass
          $ div_ [class_ "grid grid-cols-2 gap-3 max-xl:grid-cols-1"]
          $ forM_ ([("container-detail-cpu", "CPU usage", "cores", "container.cpu.usage", "CPU usage"), ("container-detail-memory", "Memory working set", "bytes", "container.memory.working_set", "working-set memory")] :: [(Text, Text, Text, Text, Text)]) \(wid, title, unit, metric, measure) ->
            div_ [class_ "min-h-56"] $ Widget.widget_ (Widget.infraTimeseries pid wid title unit (metricQuery metric)){Widget.description = Just $ "Average " <> measure <> " reported for each container in every time bucket."}
        pivotLinks_ pivots
      where
        dash = fromMaybe "—"
        pct = dash . fmap pctText
        metadata = mapMaybe sequenceA [("Cluster", r.cluster), ("Pod", r.podName), ("Namespace", r.namespace), ("Node / host", r.nodeName), ("Workload", r.workload)]
        availableSignals = length $ catMaybes [r.cpuCores, r.cpuLimit, r.memBytes, r.memLimit]
        subject =
          kqlFilter
            $ ( case r.scope of
                  ScopeContainer -> [("coalesce(resource.k8s.container.name, resource.container.name)", Just r.containerName), ("resource.k8s.pod.name", r.podName)]
                  ScopePod -> [("resource.k8s.pod.name", Just r.containerName)]
                  ScopeHost -> [(nodeField, Just r.containerName)]
              )
            <> if r.scope == ScopeHost then [] else [("resource.k8s.namespace.name", r.namespace), (clusterField, r.cluster), (nodeField, r.nodeName)]
        metricQuery metric = "metrics | where metric_name == \"" <> metric <> "\" and " <> subject <> " | summarize avg(value) by bin_auto(timestamp)"
        pivots =
          [ ("View logs", (urls.logExplorer pid).logExplorerGet (Just subject) Nothing window.sinceQuery window.fromQuery window.toQuery Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing)
          , ("View metrics", (urls.traces pid).metricsOVGetH Nothing window.fromQuery window.toQuery window.sinceQuery Nothing (Just $ maybe "container." (const "k8s.") r.podName) Nothing Nothing Nothing Nothing Nothing)
          ]


-- | Equality on every field; a missing value must be absent (@== null@), not unconstrained.
kqlFilter :: [(Text, Maybe Text)] -> Text
kqlFilter fields = T.intercalate " and " [field <> "==" <> maybe "null" kqlQuoted value | (field, value) <- fields]


nodeField, clusterField :: Text
nodeField = "coalesce(resource.k8s.node.name, resource.host.name)"
clusterField = "coalesce(resource.k8s.cluster.name, resource.k8s.cluster.uid)"


-- $setup
-- `namespace` names a field of both ContainerFilters and ContainerRow, so a record update
-- mentioning only it is ambiguous in the doctest session. These build filters
-- positionally rather than by update.
-- >>> :set -XOverloadedStrings -XOverloadedRecordDot
-- >>> import Data.Vector qualified as V
-- >>> import Models.Telemetry.Containers (ContainerRow (..), Scope (..))
-- >>> let emptyRow n = ContainerRow n ScopeContainer Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing False
-- >>> let noFilters = ContainerFilters Nothing Nothing Nothing Nothing Nothing
-- >>> let nsFilter ns = ContainerFilters Nothing ns Nothing Nothing Nothing


-- | Feeds a time window's @from@, @to@ and @since@ to a route link that takes them next.
windowed :: TimePicker.TimeWindow -> (Maybe Text -> Maybe Text -> Maybe Text -> r) -> r
windowed w link = link w.fromQuery w.toQuery w.sinceQuery
