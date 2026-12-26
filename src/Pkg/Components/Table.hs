module Pkg.Components.Table (
  Table (..),
  inventoryTable,
  TableRows (..),
  TableResponse (..),
  Column (..),
  Config (..),
  Features (..),
  SelectControl (..),
  TableTabs (..),
  selectControl_,
  facetsConfig,
  FacetsConfig (..),
  FacetLayout (..),
  FacetNode (..),
  FacetContent (..),
  FacetOverflow (..),
  FacetChoice (..),
  sidebar_,
  facetNode_,
  facetChoice_,
  facetTail_,
  facetHeadCount,
  countedFilter,
  SearchMode (..),
  BulkAction (..),
  TabFilter (..),
  TabFilterOpt (..),
  SortConfig (..),
  SortableConfig (..),
  TreeConfig (..),
  ZeroState (..),
  EmptyStateAction (..),
  -- Pagination
  Pagination (..),
  -- Header actions (sort/filter dropdowns in header)
  TableHeaderActions (..),
  FilterMenu (..),
  FilterOption (..),
  multiSelectFilter,
  facetActions,
  withQuery,
  -- Sorting types and utilities
  SortOrder (..),
  SortField (..),
  parseSortParam,
  -- Column builders
  col,
  withSort,
  withAttrs,
  fillCol,
  withColHeaderExtra,
  headerHint_,
) where

import Data.Default (Default (..))
import Data.Foldable.WithIndex (iforM_)
import Data.List (lookup)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Vector qualified as V
import Lucid
import Lucid.Aria qualified as Aria
import Lucid.Htmx
import Lucid.Hyperscript (__)
import Pages.BodyWrapper (PageCtx)
import Pages.Components (EmptyStateAction (..), EmptyStateCfg (..), EmptyStateSize (..), emptyState_, filterInputAttr_, keyboardActivateAttr_, mergedAttrs, morphTarget_, pollSelfAttrs_, searchInput_, swapTarget_, timeRefreshListener_)
import Pkg.DeriveUtils (SortField (..), SortOrder (..))
import Relude
import Utils (LoadingSize (..), LoadingType (..), TabStrip (..), deleteParam, faSprite_, fmtInt, loadingIndicator_, navTabAttrs, navTabStrip_, popoverPanel_, popoverTrigger_, prettyPrintCount, toUriStr, uiToggle_)


-- Core Types

type role Column nominal
data Column a where
  Column
    :: { name :: Text
       , render :: a -> Html ()
       , attrs :: [Attribute]
       , sortField :: Maybe Text
       , align :: Maybe Text
       , headerExtra :: Maybe (Html ()) -- Extra content rendered after column name in th
       }
    -> Column a


type role Table nominal
data Table a = Table
  { config :: Config
  , columns :: [Column a]
  , rows :: V.Vector a
  , features :: Features a
  }


inventoryTable :: Text -> Text -> Table a
inventoryTable name url =
  Table
    { -- These tables outgrow most screens, so the name column stays put while the metrics scroll past it.
      -- The pinned cell is opaque; a row's hover tint is layered on as an image so it still shows.
      config =
        def
          { elemID = name <> "Form"
          , containerId = Just target
          , addPadding = True
          , renderAsTable = True
          , tableClasses = (def :: Config).tableClasses <> " [&_tr>:first-child]:sticky [&_tr>:first-child]:left-0 [&_tr>:first-child]:shadow-[inset_-1px_0_0_var(--color-strokeWeak)] [&_th:first-child]:z-[2] [&_td:first-child]:z-[1] [&_td:first-child]:bg-bgRaised [&_tr:hover>td:first-child]:bg-[linear-gradient(var(--color-fillWeak),var(--color-fillWeak))]"
          }
    , columns = []
    , rows = V.empty
    , features = def{header = Just $ timeRefreshListener_ target url, search = Just ClientSide, searchPlaceholder = Just $ "Search " <> name, customizeColumns = True, exportName = Just name}
    }
  where
    target = name <> "Container"


-- TableRows for pagination - renders rows + pagination footer
type role TableRows nominal
data TableRows a = TableRows
  { columns :: [Column a]
  , rows :: V.Vector a
  , renderAsTable :: Bool
  , rowId :: Maybe (a -> Text)
  , rowGroup :: Maybe (a -> Maybe Text)
  , rowAttrs :: Maybe (a -> [Attribute])
  , rowLink :: Maybe (a -> Text)
  , pagination :: Maybe Pagination
  }


-- Pagination configuration for table footer
data Pagination = Pagination
  { currentPage :: Int -- 0-indexed
  , perPage :: Int -- 25, 50, or 100
  , totalCount :: Int -- Total items from COUNT(*) OVER()
  , baseUrl :: Text -- URL without page/per_page params
  , targetId :: Text -- HTMX target container id
  }
  deriving stock (Eq, Show)


data SearchMode
  = ClientSide
  | ServerSide Text
  | -- | The url and the current search. Replaces the whole container, so counts, filters and pages follow the search.
    ServerPage Text Text


-- | Features default to no optional behavior.
--
-- >>> let html = renderText $ toHtml (Table def [] V.empty def :: Table ())
-- >>> any @[] (`TL.isInfixOf` html) ["facet-rail", "<input", "<button", "<select", "data-nav-tab-strip"]
-- False
data Features a = Features
  { rowLink :: Maybe (a -> Text)
  , rowId :: Maybe (a -> Text)
  , rowLabel :: Maybe (a -> Text)
  , rowGroup :: Maybe (a -> Maybe Text)
  , rowAttrs :: Maybe (a -> [Attribute])
  , selectRow :: Maybe (a -> Bool)
  , bulkActions :: [BulkAction]
  , search :: Maybe SearchMode
  , searchPlaceholder :: Maybe Text
  , sort :: Maybe SortConfig
  , sortableColumns :: Maybe SortableConfig -- HTMX-powered column sorting
  , tableHeaderActions :: Maybe TableHeaderActions -- Sort/filter dropdowns in header
  , pagination :: Maybe Pagination -- Page-based pagination with per-page selector
  , zeroState :: Maybe ZeroState
  , header :: Maybe (Html ())
  , treeConfig :: Maybe (TreeConfig a)
  , facets :: Maybe TableHeaderActions
  , resultSummary :: Maybe Text
  , summaryInfo :: Maybe (Html ()) -- help beside the summary
  , exportName :: Maybe Text
  , customizeColumns :: Bool
  , grouping :: Maybe SelectControl
  , tabs :: Maybe TableTabs
  }
  deriving stock (Generic)
  deriving anyclass (Default)


-- $setup
-- >>> :set -XTypeApplications -XOverloadedRecordDot -XOverloadedStrings
-- >>> import Data.Default (def)
-- >>> import Data.Vector qualified as V
-- >>> import Data.Text.Lazy qualified as TL
-- >>> import Lucid (renderText, toHtml)


data Config = Config
  { tableClasses :: Text
  , thClasses :: Text
  , containerClasses :: Text
  , showHeader :: Bool
  , elemID :: Text
  , containerId :: Maybe Text -- Outer container id for HTMX targeting
  , refreshOnEvent :: Maybe (Text, Text)
  -- ^ (event name, GET url): container re-fetches itself when the named HX-Trigger event
  -- fires anywhere on the page. /Requires/ 'containerId' to be set; without it the
  -- table has no element to attach the listener to and refreshOnEvent is a no-op.
  , deferredUrl :: Maybe Text
  -- ^ GET url the container re-fetches once on load, replacing itself. Lets a page ship a
  -- cheap shell (rows without expensive stats) and fill it in afterwards, so a slow
  -- aggregate never blocks first paint. Like 'refreshOnEvent', requires 'containerId'.
  , renderAsTable :: Bool -- True for table mode, False for list mode
  , addPadding :: Bool -- When True, wraps table in div with px-4 pt-2 pb-2 padding
  , bulkActionsInHeader :: Maybe Int -- Column index (0-based) to place bulk actions in header; Nothing uses toolbar
  , noSurface :: Bool -- When True, removes surface-raised class from grid wrapper (for embedded tables)
  , noDividers :: Bool -- When True, removes divide-y separators between rows
  , gridClasses :: Text -- The scroll box's y overflow; a height cap here keeps the sticky header in view
  , zeroStateSize :: EmptyStateSize -- Empty-state scale when the table has no rows
  }


data SelectControl = SelectControl
  { name :: Text
  , label :: Text
  , current :: Text
  , options :: [(Text, Text)] -- (value, label)
  , baseUrl :: Text
  , targetId :: Text
  }


data TableTabs = TableTabs
  { label :: Text
  , options :: [(Text, Text, Bool)] -- (label, url, active)
  }


-- Supporting Types

-- | A toolbar action over the checked rows. With @choices@ it opens a menu and each
-- @(label, uri)@ posts the selection to its own uri (bulk priority, bulk assign).
data BulkAction = BulkAction
  { icon :: Maybe Text
  , title :: Text
  , uri :: Text
  , choices :: [(Text, Text)]
  }


data TabFilter = TabFilter
  { current :: Text
  , currentURL :: Text
  , options :: [TabFilterOpt]
  }


data TabFilterOpt = TabFilterOpt
  { name :: Text
  , count :: Maybe Int
  }


data SortConfig = SortConfig
  { current :: Text
  , currentURL :: Text
  , options :: [(Text, Text, Text)] -- (title, description, identifier)
  }


data ZeroState = ZeroState
  { icon :: Text
  , title :: Text
  , description :: Text
  , action :: EmptyStateAction
  }


-- Sortable column config for HTMX-powered column sorting
data SortableConfig = SortableConfig
  { currentSort :: Text -- e.g. "+name" or "-updated_at"
  , baseUrl :: Text -- URL without sort param
  , targetId :: Text -- HTMX target for partial update
  }
  deriving stock (Eq, Show)


-- Tree config for hierarchical row display
data TreeConfig a = TreeConfig
  { rowLevel :: a -> Int
  , rowPath :: a -> Text
  , isGroupRow :: a -> Bool
  }


-- Header Actions (sort/filter dropdowns in table header)
data TableHeaderActions = TableHeaderActions
  { baseUrl :: Text
  , targetId :: Text
  , sortOptions :: [(Text, Text, Text)] -- (title, description, sortKey)
  , currentSort :: Text
  , filterMenus :: [FilterMenu]
  , activeFilters :: [(Text, [Text])] -- (category, [values])
  }


data FilterMenu = FilterMenu
  { label :: Text -- e.g. "Tags"
  , paramName :: Text -- query param name e.g. "tag"
  , options :: [FilterOption]
  , multiSelect :: Bool -- True for multi-select, False for single-select
  }
  deriving stock (Eq, Show)


data FilterOption = FilterOption
  { label :: Text
  , value :: Text
  , isActive :: Bool
  , count :: Maybe Int
  }
  deriving stock (Eq, Show)


multiSelectFilter :: Text -> Text -> [Text] -> [Text] -> FilterMenu
multiSelectFilter label paramName selected values =
  FilterMenu
    { label
    , paramName
    , options = [FilterOption value value (value `elem` selected) Nothing | value <- values]
    , multiSelect = True
    }


-- | Count each inventory row once per value, before applying any filters.
--
-- >>> map (\o -> (o.value, o.count)) (countedFilter "Runtime" "runtime" Nothing id (V.fromList [["a", "a"], ["a", "b"], [""]])).options
-- [("a",Just 2),("b",Just 1)]
countedFilter :: Text -> Text -> Maybe Text -> (a -> [Text]) -> V.Vector a -> FilterMenu
countedFilter label paramName selected valuesOf rows = FilterMenu label paramName options False
  where
    counts = Map.fromListWith (+) [(value, 1) | row <- V.toList rows, value <- ordNub (valuesOf row), not (T.null value)]
    options = [FilterOption value value (Just value == selected) (Just count) | (value, count) <- Map.toAscList counts]


-- | Header actions for a filter-only inventory table. The active-filter chips are read back
-- off the menus, so a facet's label and selected value are written exactly once.
facetActions :: Text -> Text -> [FilterMenu] -> TableHeaderActions
facetActions baseUrl targetId filterMenus =
  TableHeaderActions
    { baseUrl = foldl' withQuery baseUrl [menu.paramName <> "=" <> toUriStr opt.value | menu <- filterMenus, opt <- menu.options, opt.isActive]
    , targetId
    , sortOptions = []
    , currentSort = ""
    , filterMenus
    , activeFilters = [(menu.label, selected) | menu <- filterMenus, let selected = [o.value | o <- menu.options, o.isActive], not $ null selected]
    }


-- Default Instances

instance Default Config where
  def =
    Config
      { tableClasses = "table table-sm w-full relative"
      , -- Headers never wrap: a wide table scrolls (the grid is overflow-x-auto) instead of squeezing labels.
        thClasses = "text-left bg-bgAlternate sticky top-0 overflow-hidden whitespace-nowrap"
      , containerClasses = "w-full mx-auto space-y-2"
      , showHeader = True
      , elemID = "tableContainer"
      , containerId = Nothing
      , refreshOnEvent = Nothing
      , deferredUrl = Nothing
      , renderAsTable = False
      , addPadding = False
      , bulkActionsInHeader = Nothing
      , noSurface = False
      , noDividers = False
      , gridClasses = "overflow-y-hidden"
      , zeroStateSize = ESFull
      }


-- ToHtml Instance

instance ToHtml (Table a) where
  {-# INLINE toHtml #-}
  toHtml = toHtmlRaw . renderTable
  {-# INLINE toHtmlRaw #-}
  toHtmlRaw = toHtmlRaw . renderTable


-- TableRows ToHtml - only renders rows + pagination link for load more

instance ToHtml (TableRows a) where
  toHtml = toHtmlRaw . renderTableRows
  toHtmlRaw = toHtmlRaw . renderTableRows


-- | A table endpoint's response: the whole page, or only the rows a load-more/search swap appends.
data TableResponse a = TablePage (PageCtx (Table a)) | TableRowsOnly (TableRows a)


instance ToHtml (TableResponse a) where
  toHtml = \case TablePage p -> toHtml p; TableRowsOnly r -> toHtml r
  toHtmlRaw = toHtml


{-# INLINE renderTableRows #-}
renderTableRows :: forall a. TableRows a -> Html ()
renderTableRows tr = do
  renderBody []
    $ Table
      { config = (def :: Config){renderAsTable = tr.renderAsTable}
      , columns = tr.columns
      , rows = tr.rows
      , features = (def :: Features a){rowId = tr.rowId, rowAttrs = tr.rowAttrs, rowLink = tr.rowLink, rowGroup = tr.rowGroup}
      }
  whenJust tr.pagination renderPaginationFooter


-- Tab Filter ToHtml

instance ToHtml TabFilter where
  toHtmlRaw = toHtml
  toHtml tf =
    navTabStrip_ ViewTabs "Filter" "tabs-xs md:tabs-sm" [(tabLabel opt, withQuery (deleteParam "filter" tf.currentURL) ("filter=" <> toUriStr opt.name), opt.name == tf.current) | opt <- tf.options]
    where
      tabLabel :: Monad m => TabFilterOpt -> HtmlT m ()
      tabLabel opt = do
        span_ $ toHtml opt.name
        whenJust opt.count \c -> when (c > 0) $ span_ [class_ "absolute top-[1px] -right-[5px] text-textInverse-strong text-xs font-medium rounded-full px-1 bg-fillError-strong"] $ show c


-- Shared bits

-- | Append a query fragment to a url, picking @?@ or @&@.
--
-- The separator must be computed on the url as passed — single-select filters
-- delete the target param first, so a page whose only param was the filter
-- gets @?@ back, not a malformed @&@ (regression: /x&filter=bar):
--
-- >>> withQuery (deleteParam "filter" "/x?filter=old") "filter=bar"
-- "/x?filter=bar"
-- >>> withQuery "/x?a=1" "filter=bar"
-- "/x?a=1&filter=bar"
withQuery :: Text -> Text -> Text
withQuery url q = url <> bool "?" "&" ("?" `T.isInfixOf` url) <> q


selectAllCheckbox_ :: Html ()
selectAllCheckbox_ = uiToggle_ [term "aria-label" "Select All", class_ "checkbox checkbox-sm checked:checkbox-primary", [__| on click set .bulkactionItemCheckbox.checked to my.checked |]]


sortLoader_ :: Html ()
sortLoader_ = div_ [class_ "p-12 fixed rounded-lg shadow-sm bg-bgOverlay top-1/2 left-1/2 transform -translate-x-1/2 -translate-y-1/2 htmx-indicator loading loading-dots loading-md", id_ "sortLoader"] ""


-- | Icon + label button that opens the popover @popId@ (sort/filter dropdown triggers).
dropdownTriggerBtn_ :: Text -> Text -> Text -> Html ()
dropdownTriggerBtn_ icon label popId =
  button_ ([class_ "btn btn-xs shadow-none text-xs font-normal border border-strokeWeak text-textWeak bg-transparent", type_ "button"] <> popoverTrigger_ popId) do
    faSprite_ icon "regular" "h-3 w-3"
    span_ $ toHtml label


-- | Sort dropdown: trigger + popover of options. @optAttrs@ turns a sort key into its link/htmx attrs;
-- the first option is the implicit default when @current@ is empty.
sortDropdown_ :: Text -> [Attribute] -> [(Text, Text, Text)] -> Text -> Text -> (Text -> [Attribute]) -> Html ()
sortDropdown_ popId panelAttrs opts current fallbackLabel optAttrs = do
  let defaultKey = maybe "" (\(_, _, k) -> k) (listToMaybe opts)
  dropdownTriggerBtn_ "sort" (maybe fallbackLabel (\(t, _, _) -> t) $ find (\(_, _, k) -> k == current) opts) popId
  div_ (panelAttrs <> popoverPanel_ popId) $ forM_ opts \(title, desc, k) ->
    sortOption_ (current == k || (current == "" && k == defaultKey)) (optAttrs k <> [hxIndicator_ "#sortLoader"]) title desc
  where
    -- One row of a sort dropdown; @linkAttrs@ carries either an href or the htmx swap attrs.
    sortOption_ :: Bool -> [Attribute] -> Text -> Text -> Html ()
    sortOption_ isActive linkAttrs title desc =
      a_ ([class_ $ "flex flex-row px-3 py-2 hover:bg-fillBrand-weak rounded-md cursor-pointer " <> bool "" " text-textBrand " isActive] <> linkAttrs) do
        div_ [class_ "flex flex-col items-center justify-center px-1"] $ if isActive then faSprite_ "icon-checkmark4" "solid" "w-4 h-4" else div_ [class_ "w-4 h-4"] ""
        div_ [class_ "grow"] do
          span_ [class_ "block text-sm font-medium"] $ toHtml title
          span_ [class_ "block text-xs text-textWeak"] $ toHtml desc


-- Core Rendering Functions

renderTable :: Table a -> Html ()
renderTable tbl =
  let isEmpty = V.null tbl.rows && isJust tbl.features.zeroState
      searching = case tbl.features.search of
        Just (ServerPage _ current) -> not $ T.null current
        _ -> False
      tableMain = do
        sequence_ tbl.features.header
        forM_ tbl.features.tabs $ \tabs -> navTabStrip_ ViewTabs tabs.label "tabs-sm mx-3 w-fit" [(toHtml label, url, active) | (label, url, active) <- tabs.options]
        when (isJust tbl.features.resultSummary || isJust tbl.features.exportName || tbl.features.customizeColumns || isJust tbl.features.grouping || isJust tbl.features.facets) renderResultToolbar
        -- Scrolls horizontally rather than clipping. `overflow-hidden` silently cut off whatever
        -- did not fit: Containers, Kubernetes and Images each need 1460-1820px and get ~1250
        -- with the facet rail open, so 200-570px of columns were unreachable — no scrollbar, no
        -- way to see them at all.
        --
        -- Only the x axis changes: `overflow-hidden` already set overflow-y to hidden, so this
        -- box was a scroll container in both axes before and still is, and the sticky `thead`
        -- resolves against exactly what it did before (verified in-browser).
        div_ [class_ $ "grid overflow-x-auto " <> tbl.config.gridClasses <> " my-0 group/grid" <> if tbl.config.noSurface then "" else " surface-table", id_ $ tbl.config.elemID <> "_grid"] do
          form_ [class_ $ "flex flex-col w-full" <> bool " divide-y" "" tbl.config.noDividers, id_ tbl.config.elemID, onkeydown_ "return event.key != 'Enter' || event.target.tagName != 'INPUT';"] do
            when ((isJust tbl.features.rowId || isJust tbl.features.sort) && isNothing tbl.config.bulkActionsInHeader) renderToolbar
            when isEmpty $ whenJust tbl.features.zeroState \zs ->
              emptyState_ def{icon = mfilter (not . T.null) (Just zs.icon), size = tbl.config.zeroStateSize, action = zs.action} zs.title zs.description
            unless isEmpty
              $ div_ [class_ "w-full flex-col"] do
                whenJust tbl.features.search \_ -> span_ [id_ "searchIndicator", class_ "htmx-indicator loading loading-sm loading-dots mx-auto"] ""
                div_ [id_ "rowsContainer", class_ $ bool " divide-y" "" tbl.config.noDividers] renderRows
      -- Room for the floating bulk-action bar; only selectable tables raise it.
      tableContent = div_ ([class_ $ tbl.config.containerClasses <> bool "" " pb-24" (not isEmpty && isJust tbl.features.rowId), id_ $ tbl.config.elemID <> "_page"] <> [data_ "table-columns" tbl.config.elemID | tbl.features.customizeColumns]) do
        -- A search that finds nothing keeps its box, or there would be no way to change it.
        unless (isEmpty && not searching) $ whenJust tbl.features.search $ renderSearch (fromMaybe "Search" tbl.features.searchPlaceholder)
        case tbl.features.facets of
          Just facets -> div_ [class_ "flex items-start gap-4 max-lg:flex-col"] do
            sidebar_ $ facetsConfig facets
            div_ [class_ "min-w-0 w-full flex-1 space-y-3"] tableMain
          Nothing -> tableMain
        -- Pagination footer outside the raised surface
        whenJust tbl.features.pagination renderPaginationFooter
      paddedContent = if tbl.config.addPadding then div_ [class_ "max-md:px-2 px-4 pt-2 pb-2"] tableContent else tableContent
      -- A deferred fill-in wins over the event refresh: the response it swaps in carries
      -- its own refreshOnEvent, so the listener is re-established rather than lost.
      refreshAttrs cid = case (tbl.config.deferredUrl, tbl.config.refreshOnEvent) of
        (Just url, _) -> pollSelfAttrs_ cid url "load"
        (Nothing, Just (evt, url)) -> pollSelfAttrs_ cid url $ evt <> " from:body"
        (Nothing, Nothing) -> []
   in maybe paddedContent (\cid -> div_ ([class_ "w-full", id_ cid] <> refreshAttrs cid) paddedContent) tbl.config.containerId
  where
    renderRows :: Html ()
    renderRows
      | tbl.config.renderAsTable = do
          treeCollapseStyle
          table_ [class_ $ tbl.config.tableClasses <> if tbl.config.noDividers then " no-dividers" else ""] do
            when tbl.config.showHeader
              $ thead_ do
                tr_ do
                  when (isJust tbl.features.rowId)
                    $ th_ [class_ $ tbl.config.thClasses <> " w-8 max-md:hidden"] selectAllCheckbox_
                  forM_ (zip [0 ..] tbl.columns) \(idx, c) -> do
                    let sortable = (,) <$> c.sortField <*> tbl.features.sortableColumns
                        thAttrs = [class_ $ unwords $ filter (not . T.null) [tbl.config.thClasses, fromMaybe "" c.align, bool "" "cursor-pointer hover:bg-fillWeak" (isJust sortable)]]
                        sortAttrs = foldMap (\(field, cfg) -> swapTarget_ cfg.targetId (toggleSortUrl cfg field)) sortable
                        sortOrder = sortable >>= \(field, cfg) -> lookup cfg.currentSort [("-" <> field, Desc), ("+" <> field, Asc)]
                    th_ (mergedAttrs $ c.attrs <> thAttrs <> sortAttrs <> [data_ "column-key" c.name]) do
                      span_ [class_ $ "flex items-center gap-2 min-w-0" <> bool "" " flex-wrap" (tbl.config.bulkActionsInHeader == Just idx)] do
                        span_ [class_ $ bool "max-md:hidden" "" (idx > 0 || isNothing tbl.features.rowId)] $ toHtml c.name
                        sequence_ c.headerExtra
                        whenJust sortOrder \case
                          Asc -> faSprite_ "arrow-up" "regular" "w-3 h-3"
                          Desc -> faSprite_ "arrow-down" "regular" "w-3 h-3"
                        when (isJust sortable && isNothing sortOrder) $ faSprite_ "arrows-up-down" "regular" "w-3 h-3 opacity-30"
                        when (tbl.config.bulkActionsInHeader == Just idx) do
                          -- Selection actions replace nothing and appear only once a row is checked.
                          span_ [class_ "hidden group-has-[.bulkactionItemCheckbox:checked]/grid:md:inline-flex gap-2 ml-2 items-center"] do
                            forM_ tbl.features.bulkActions $ bulkActionBtn_ "btn-xs" "h-3 w-3"
                            unless (null tbl.features.bulkActions || isNothing tbl.features.tableHeaderActions) $ span_ [class_ "w-px h-5 bg-strokeWeak mx-1"] ""
                          -- Sort/filter give way to the selection actions so the header stays one line.
                          whenJust tbl.features.tableHeaderActions $ span_ [class_ $ bool "group-has-[.bulkactionItemCheckbox:checked]/grid:md:hidden" "" (null tbl.features.bulkActions)] . renderHeaderTableActions
            renderBody [id_ $ tbl.config.elemID <> "_tbody"] tbl
      | otherwise = renderBody [] tbl
      where
        -- CSS owns descendant visibility so HTMX morphs never lose collapsed state.
        treeCollapseStyle = forM_ tbl.features.treeConfig \tc ->
          let esc = T.replace "<" "\\3c " . T.replace "\"" "\\\"" . T.replace "\\" "\\\\"
              groups = [esc (tc.rowPath r) | r <- V.toList tbl.rows, tc.isGroupRow r]
           in unless (null groups)
                $ style_
                $ foldMap (\p -> "#" <> tbl.config.elemID <> "_tbody:has(>[data-tree-path=\"" <> p <> "\"][data-tree-collapsed=\"true\"])>[data-tree-path^=\"" <> p <> ".\"]{display:none}") groups

    toggleSortUrl :: SortableConfig -> Text -> Text
    toggleSortUrl cfg field = withQuery (deleteParam "sort" cfg.baseUrl) $ "sort=" <> toUriStr (bool "+" "-" (cfg.currentSort == "+" <> field) <> field)

    renderHeaderTableActions :: TableHeaderActions -> Html ()
    renderHeaderTableActions actions = span_ [class_ "inline-flex flex-wrap items-center gap-2 ml-2"] do
      unless (null actions.sortOptions) $ renderSortDropdown actions
      unless (null actions.filterMenus) $ renderFilterDropdown actions
      renderFilterChips actions
      where
        renderSortDropdown :: TableHeaderActions -> Html ()
        renderSortDropdown a = do
          div_ [class_ "inline-block", data_ "tippy-content" "Sort by"]
            $ sortDropdown_ "sortDropdown" [class_ "dropdown dropdown-start bg-bgRaised p-1 text-sm normal-case border border-strokeWeak z-50 w-72 rounded-md shadow-lg mt-1"] a.sortOptions a.currentSort "Sort"
            $ \k -> swapTarget_ a.targetId (withQuery (deleteParam "sort" a.baseUrl) $ "sort=" <> toUriStr k)
          sortLoader_
        renderFilterDropdown :: TableHeaderActions -> Html ()
        renderFilterDropdown a = do
          let popId = "filterDropdown"
          div_ [class_ "inline-block", data_ "tippy-content" "Filter by"] do
            dropdownTriggerBtn_ "filter" ("Filter" <> if null a.activeFilters then "" else " (" <> show (sum $ map (length . snd) a.activeFilters) <> ")") popId
            div_
              ([class_ "dropdown dropdown-start bg-bgRaised p-1 text-sm normal-case border border-strokeWeak z-50 w-60 rounded-md shadow-lg mt-1"] <> popoverPanel_ popId)
              do
                div_ [class_ "flex items-center justify-between px-3 py-2 text-sm font-semibold text-textStrong border-b border-strokeWeak"] do
                  span_ "Select Filter"
                  button_
                    ([type_ "button", class_ "text-xs text-textBrand cursor-pointer flex items-center gap-1"] <> swapTarget_ a.targetId (clearFiltersUrl a))
                    ("Clear all" >> faSprite_ "xmark" "regular" "w-3 h-3")
                div_ [class_ "p-1"] $ forM_ a.filterMenus (renderFilterMenuItem a)
        renderFilterMenuItem :: TableHeaderActions -> FilterMenu -> Html ()
        renderFilterMenuItem a menu = div_ [class_ "relative"] do
          let subPopId = "filterSub_" <> menu.paramName
          button_
            ([class_ "flex items-center justify-between w-full px-3 py-2 text-sm rounded hover:bg-fillWeak cursor-pointer", type_ "button"] <> popoverTrigger_ subPopId)
            do
              span_ $ toHtml $ "By " <> menu.label
              faSprite_ "chevron-right" "regular" "w-3 h-3"
          div_
            [ class_ "dropdown dropdown-right bg-bgRaised rounded-lg shadow-lg w-48 normal-case border border-strokeWeak max-h-60 overflow-y-auto"
            , term "popover" "auto"
            , id_ subPopId
            , style_ $ "position-try: flip-inline; position-anchor: --anchor-" <> subPopId
            ]
            do
              div_ [class_ "px-3 py-2 text-sm font-semibold text-textStrong border-b border-strokeWeak"] $ toHtml menu.label
              div_ [class_ "p-1"] $ forM_ menu.options (facetChoice_ . filterChoice a menu)

    renderToolbar :: Html ()
    renderToolbar =
      div_ [class_ $ "flex py-3 gap-8 items-center " <> if tbl.config.renderAsTable then "" else "bg-fillWeaker"] do
        when (isJust tbl.features.rowId && not tbl.config.renderAsTable)
          $ div_ [class_ "h-4 flex space-x-3 w-8 items-center"] do
            span_ [class_ "w-2 h-full"] ""
            selectAllCheckbox_
        div_ [class_ "grow flex flex-row gap-2"] do
          forM_ tbl.features.bulkActions $ bulkActionBtn_ "btn-sm" "h-4 w-4"
          whenJust tbl.features.sort \sortCfg -> do
            div_ [class_ "inline-block"]
              $ sortDropdown_ "sortMenuDiv" [hxBoost_ "true", class_ "dropdown dropdown-end bg-bgRaised p-1 text-sm border border-strokeWeak mt-2 w-72 origin-top-right rounded-md shadow-lg"] sortCfg.options sortCfg.current sortCfg.current
              $ \k -> [href_ $ withQuery (deleteParam "sort" sortCfg.currentURL) ("sort=" <> toUriStr k)]
            sortLoader_

    renderSearch :: Text -> SearchMode -> Html ()
    renderSearch searchPlaceholder searchMode =
      searchInput_ "w-full h-9 bg-transparent border-strokeWeak shadow-none" searchPlaceholder case searchMode of
        ServerSide url -> [name_ "search", id_ "search_box", hxTrigger_ "keyup changed delay:500ms", hxGet_ url, hxTarget_ "#rowsContainer", hxSwap_ "innerHTML", hxIndicator_ "#searchIndicator"]
        ServerPage url current -> [name_ "search", id_ $ tbl.config.elemID <> "_search", value_ current, hxTrigger_ "input changed delay:300ms, search", hxGet_ url, hxPushUrl_ "true", term "hx-sync" "this:replace"] <> foldMap morphTarget_ tbl.config.containerId
        ClientSide -> [filterInputAttr_ $ "#" <> tbl.config.elemID <> "_page .itemsListItem"]

    renderResultToolbar :: Html ()
    renderResultToolbar = div_ [class_ "flex min-h-9 flex-wrap items-center justify-between gap-2"] do
      whenJust tbl.features.resultSummary $ \summary -> div_ [class_ "flex items-center gap-1.5"] do
        span_ [class_ "text-sm text-textWeak", role_ "status", Aria.live_ "polite"] $ toHtml summary
        sequence_ tbl.features.summaryInfo
      forM_ tbl.features.facets $ \facets -> div_ [class_ "flex flex-wrap gap-2"] $ renderFilterChips facets
      div_ [class_ "ml-auto flex flex-wrap items-center gap-2"] do
        forM_ tbl.features.grouping selectControl_
        forM_ tbl.features.exportName $ \name ->
          button_
            [ type_ "button"
            , class_ "btn btn-xs border border-strokeWeak bg-transparent font-normal text-textWeak shadow-none"
            , onclick_ $ "window.exportTableCsv('#" <> tbl.config.elemID <> "_grid table','" <> name <> ".csv')"
            ]
            $ faSprite_ "download" "solid" "h-3 w-3"
            >> "Export"
        when tbl.features.customizeColumns do
          button_ ([type_ "button", class_ "btn btn-xs border border-strokeWeak bg-transparent font-normal text-textWeak shadow-none"] <> popoverTrigger_ (tbl.config.elemID <> "-columns")) do
            faSprite_ "table-columns" "regular" "h-3 w-3"
            "Customize"
          -- CSS owns visibility; the checkbox only restores a stored choice. @data-forced@ marks a
          -- user choice, so ticking a column that a breakpoint hides shows it.
          style_ $ flip foldMap tbl.columns \c ->
            let rule toggle display = "#" <> tbl.config.elemID <> "_page:has([data-column-toggle=\"" <> c.name <> "\"]" <> toggle <> ") [data-column-key=\"" <> c.name <> "\"]{display:" <> display <> "}"
             in rule "[data-forced]:not(:checked)" "none" <> rule "[data-forced]:checked" "table-cell"
          div_
            ( popoverPanel_ (tbl.config.elemID <> "-columns")
                <> [ class_ "dropdown dropdown-end z-50 mt-1 w-56 rounded-md border border-strokeWeak bg-bgRaised p-2 text-sm shadow-lg"
                   , [__|on beforetoggle if event.newState is 'open' send syncColumn to <[data-column-toggle]/> in me end
              on resize from window if me.matches(':popover-open') send syncColumn to <[data-column-toggle]/> in me end|]
                   ]
            )
            do
              span_ [class_ "block px-2 pb-1 text-xs font-semibold text-textStrong"] "Visible columns"
              forM_ tbl.columns $ \column -> label_ [class_ "flex cursor-pointer items-center gap-2 rounded px-2 py-1.5 hover:bg-fillWeak"] do
                let storageKey = "table-columns:" <> tbl.config.elemID <> ":" <> column.name
                input_
                  [ type_ "checkbox"
                  , checked_
                  , class_ "checkbox checkbox-xs"
                  , id_ storageKey -- a morph pairs unnamed checkboxes by position, moving a choice to another column
                  , data_ "column-toggle" column.name
                  , data_ "column-storage" storageKey
                  , [__|init set saved to localStorage.getItem(@data-column-storage) if saved is not null set @data-forced to 'true' then set my.checked to saved is 'true' end
                    on syncColumn if not @data-forced
                      set cell to (closest <[data-table-columns]/>).querySelector('[data-column-key="' + @data-column-toggle + '"]')
                      if cell set my.checked to getComputedStyle(cell).display is not 'none' end
                    end
                    on change set @data-forced to 'true' then call localStorage.setItem(@data-column-storage, my.checked)|]
                  ]
                toHtml column.name
              button_
                [ type_ "button"
                , class_ "btn btn-xs btn-ghost mt-1 w-full font-normal"
                , [__|on click repeat for t in <[data-column-toggle]/> in closest <[data-table-columns]/> call localStorage.removeItem(t.getAttribute('data-column-storage')) then remove @data-forced from t then send syncColumn to t end|]
                ]
                "Reset columns"


-- | Row container: @tbody@ in table mode, plain div in list mode. Shared with 'renderTableRows'
-- so htmx-swapped pages stay markup-identical to page 1.
renderBody :: [Attribute] -> Table a -> Html ()
renderBody extra tbl
  | not tbl.config.renderAsTable = div_ $ V.mapM_ (renderListRow tbl) tbl.rows
  | Just groupOf <- tbl.features.rowGroup =
      if V.null tbl.rows then body pass else groupedRows groupOf
  | otherwise = body $ V.mapM_ (renderTableRow tbl) tbl.rows
  where
    body = tbody_ extra
    columnCount = length tbl.columns + bool 0 1 (isJust tbl.features.rowId)
    groups groupOf = sortWith (fst . head) $ NE.groupAllWith (\(idx, row) -> maybeToRight idx $ groupOf row) $ zip [0 :: Int ..] (V.toList tbl.rows)
    groupedRows groupOf = iforM_ (groups groupOf) $ \idx ((_, row) :| siblings) ->
      let labelM = groupOf row
          collapsible = isNothing tbl.features.grouping && isJust labelM && not (null siblings)
          groupLabel label suffix = toHtml label >> span_ [class_ "ms-2 text-xs font-normal text-textWeak tabular-nums"] (toHtml $ fmtInt (1 + length siblings) <> suffix)
       in tbody_
            ([class_ $ if collapsible then "bg-fillWeaker/30 not-has-[.itemsListItem:not(.hidden)]:hidden not-has-[>tr:first-child_.row-group-toggle[open]]:[&>tr:not(:first-child)]:hidden" else if isJust tbl.features.grouping then "not-has-[.itemsListItem:not(.hidden)]:hidden" <> bool "" " bg-fillWeaker/30" (isJust labelM) else ""] <> if idx == 0 then extra else [])
            do
              forM_ labelM $ \label ->
                if isJust tbl.features.grouping
                  then tr_ [data_ "table-group" label] $ td_ [colspan_ $ show columnCount, class_ "px-4 py-3 text-sm font-medium text-textStrong"] $ groupLabel label " items"
                  else
                    when collapsible
                      $ tr_ [data_ "table-group" label]
                      $ td_ [colspan_ $ show columnCount, class_ "p-0"]
                      $ details_ [class_ "row-group-toggle group/disclosure", [__|on input from closest <[id$='_page']/> if event.target.type is "search" set my.open to true end|]]
                      $ summary_ [class_ "cursor-pointer px-4 py-3 text-sm font-medium text-textStrong focus-visible:outline-offset-[-2px]"]
                      $ groupLabel label " items on this page"
              mapM_ (renderTableRow tbl) (row : map snd siblings)


treeRowAttrs :: a -> TreeConfig a -> [Attribute]
treeRowAttrs row tc =
  [ data_ "tree-path" (tc.rowPath row)
  , data_ "tree-level" (show $ tc.rowLevel row)
  ]
    <> if tc.isGroupRow row
      then
        [ data_ "tree-group" "true"
        , data_ "tree-collapsed" "false"
        , term "aria-expanded" "true"
        , role_ "button"
        , tabindex_ "0"
        , term "aria-label" $ "Toggle metric namespace " <> tc.rowPath row
        , [__|on click if @data-tree-collapsed is 'true' set @data-tree-collapsed to 'false' then set @aria-expanded to 'true' else set @data-tree-collapsed to 'true' then set @aria-expanded to 'false' end|]
        , keyboardActivateAttr_
        ]
      else []


-- List mode: render columns in a flex container (no table wrapper/headers)
{-# INLINE renderListRow #-}
renderListRow :: Table a -> a -> Html ()
renderListRow tbl row = div_ (mergedAttrs $ treeAttrs <> rowAttrs <> [class_ "flex gap-4 md:gap-8 items-start itemsListItem py-3 hover:bg-fillWeak transition-colors duration-75"]) $ forM_ tbl.columns \c -> div_ c.attrs $ c.render row
  where
    rowAttrs = maybe [] ($ row) tbl.features.rowAttrs
    treeAttrs = maybe [] (treeRowAttrs row) tbl.features.treeConfig


-- | Table mode: render as table rows with columns. A @rowAttrs@ class stays separate from the row's own classes.
--
-- >>> import Lucid (class_)
-- >>> let tbl = Table (def :: Config){renderAsTable = True} [col "c" (const "x")] (V.singleton ()) (def :: Features ()){rowAttrs = Just (const [class_ "hover:bg-fillWeaker"])}
-- >>> "itemsListItem hover:bg-fillWeaker" `TL.isInfixOf` renderText (toHtml tbl)
-- True
{-# INLINE renderTableRow #-}
renderTableRow :: Table a -> a -> Html ()
renderTableRow tbl row =
  tr_ (mergedAttrs $ [class_ $ "hover:bg-fillWeak transition-colors duration-75 itemsListItem" <> bool "" " cursor-pointer" (isTreeGroup || isJust tbl.features.rowLink)] <> treeAttrs <> rowAttrs <> linkHandler) do
    whenJust tbl.features.rowId \getId ->
      td_ [class_ "w-8 align-top pt-4 max-md:hidden"]
        $ input_
        $ [term "aria-label" $ "Select " <> maybe "Item" ($ row) tbl.features.rowLabel, class_ "bulkactionItemCheckbox checkbox checkbox-sm checked:checkbox-primary", type_ "checkbox", name_ "itemId", value_ $ getId row]
        <> [checked_ | maybe False ($ row) tbl.features.selectRow]
    forM_ tbl.columns $ \c -> td_ (c.attrs <> (class_ <$> maybeToList c.align) <> [data_ "column-key" c.name]) $ c.render row
  where
    rowAttrs = maybe [] ($ row) tbl.features.rowAttrs
    treeAttrs = maybe [] (treeRowAttrs row) tbl.features.treeConfig
    isTreeGroup = maybe False (\tc -> tc.isGroupRow row) tbl.features.treeConfig
    -- Controls inside the row, and a drag that selects text, keep their own click. No @[@ in
    -- the selector: htmx ends the trigger filter at the first @]@ and the click never fires.
    -- Preload on press, not the body's hover: a cursor crossing a list loaded every row's page
    -- (one sweep of the LLM list sent TimeFusion six conversation scans in 600 ms, 2026-11-20).
    linkHandler = maybe [] (\getLink -> [hxGet_ (getLink row), hxPushUrl_ "true", hxTrigger_ "click[!target.closest('a,button,input,label,td:has(>.bulkactionItemCheckbox)') && window.getSelection().isCollapsed]", term "hx-preload" "mousedown, touchstart"] <> navTabAttrs) tbl.features.rowLink


-- | Bulk action button: enabled (via CSS) only while some row checkbox is checked.
bulkActionBtn_ :: Text -> Text -> BulkAction -> Html ()
bulkActionBtn_ btnSize iconSize blkA
  | null blkA.choices = button_ [class_ $ "btn " <> btnSize <> " normal-case btn-disabled group-has-[.bulkactionItemCheckbox:checked]/grid:text-textStrong group-has-[.bulkactionItemCheckbox:checked]/grid:bg-bgRaised group-has-[.bulkactionItemCheckbox:checked]/grid:border-strokeStrong group-has-[.bulkactionItemCheckbox:checked]/grid:pointer-events-auto!", hxPost_ blkA.uri, hxSwap_ "none"] label
  -- A top-layer popover: a nested dropdown is clipped by the header cell's overflow. It stays
  -- inside the form, so each choice still posts the checked rows.
  | otherwise = do
      button_ ([type_ "button", class_ $ "btn " <> btnSize <> " normal-case btn-disabled group-has-[.bulkactionItemCheckbox:checked]/grid:text-textStrong group-has-[.bulkactionItemCheckbox:checked]/grid:bg-bgRaised group-has-[.bulkactionItemCheckbox:checked]/grid:border-strokeStrong group-has-[.bulkactionItemCheckbox:checked]/grid:pointer-events-auto!"] <> popoverTrigger_ popId) label
      div_ (popoverPanel_ popId <> [class_ "dropdown dropdown-start menu z-50 min-w-40 mt-1 rounded-md border border-strokeWeak bg-bgRaised p-1 text-sm normal-case font-normal shadow-lg", [__|on click call me.hidePopover()|]])
        $ forM_ blkA.choices \(lbl, uri) -> button_ [type_ "button", class_ "w-full cursor-pointer rounded px-3 py-1.5 text-left text-textStrong hover:bg-fillWeaker", hxPost_ uri, hxSwap_ "none"] $ toHtml lbl
  where
    popId = "bulk-" <> T.intercalate "-" (words $ T.toLower blkA.title)
    label = do
      whenJust blkA.icon \icon -> faSprite_ icon "regular" $ iconSize <> " inline-block"
      span_ [class_ "ml-1"] $ toHtml blkA.title


renderFilterChips :: TableHeaderActions -> Html ()
renderFilterChips actions = forM_ actions.filterMenus \menu -> forM_ (filter (.isActive) menu.options) \opt ->
  button_ ([type_ "button", class_ "inline-flex items-center gap-1 rounded-md border border-strokeWeak bg-fillWeak px-2 py-0.5 text-xs text-textStrong hover:bg-fillWeaker max-md:whitespace-normal", Aria.label_ $ "Remove filter " <> menu.label <> ": " <> opt.label] <> swapTarget_ actions.targetId (deleteParamValue menu.paramName opt.value actions.baseUrl)) do
    span_ [class_ "text-textWeak"] $ toHtml $ menu.label <> ":"
    toHtml opt.label
    faSprite_ "xmark" "regular" "w-2.5 h-2.5 text-textWeak"


clearFiltersUrl :: TableHeaderActions -> Text
clearFiltersUrl actions = foldl' (\url menu -> deleteParam menu.paramName url) actions.baseUrl actions.filterMenus


-- | Adapt URL filters to the same sidebar data Explorer supplies.
facetsConfig :: TableHeaderActions -> FacetsConfig
facetsConfig actions = FacetsConfig (actions.targetId <> "-facets") "" (Just $ swapTarget_ actions.targetId $ clearFiltersUrl actions) (Just [common]) Collapsible
  where
    common =
      FacetNode "Common Filters" Nothing True [] Nothing
        $ FacetChildren
          [ FacetNode
              { label = menu.label
              , path = Just menu.paramName
              , expanded = (index < 5 && not (null menu.options)) || any (.isActive) menu.options
              , attrs = []
              , actions = Nothing
              , content = FacetValues (map (filterChoice actions menu) $ sortOn (not . (.isActive)) menu.options) ExpandValues
              }
          | (index, menu) <- zip [0 :: Int ..] actions.filterMenus
          ]


filterChoice :: TableHeaderActions -> FilterMenu -> FilterOption -> FacetChoice
filterChoice actions menu opt = FacetChoice{label = opt.label, multiSelect = menu.multiSelect, inputAttrs, marker = Nothing, count = prettyPrintCount <$> opt.count}
  where
    paramVal = menu.paramName <> "=" <> toUriStr opt.value
    -- For multi-select: toggle this value; for single-select: replace all with this value
    url
      | opt.isActive = deleteParamValue menu.paramName opt.value actions.baseUrl
      | menu.multiSelect = withQuery actions.baseUrl paramVal
      | otherwise = withQuery (deleteParam menu.paramName actions.baseUrl) paramVal
    inputAttrs =
      [ Aria.label_ opt.label
      , value_ opt.value
      , name_ $ actions.targetId <> "_filter_" <> menu.paramName
      , hxTrigger_ "change"
      ]
        <> swapTarget_ actions.targetId url
        <> [checked_ | opt.isActive]


-- | Remove a specific param=value pair from a URL (for multi-select filter toggle), in both
-- the plain and servant's list (@key[]=@) spelling.
deleteParamValue :: Text -> Text -> Text -> Text
deleteParamValue key val url = fixQueryStart $ foldl' strip url [key <> "=", key <> "[]="]
  where
    strip u k = let pair = k <> toUriStr val in T.replace ("&" <> pair) "" $ T.replace ("?" <> pair) "?" u
    fixQueryStart t = case T.breakOn "&" t of
      (before, after) | not (T.null after) && not ("?" `T.isInfixOf` before) -> before <> "?" <> T.drop 1 after
      _ -> t


selectControl_ :: SelectControl -> Html ()
selectControl_ cfg = label_ [class_ "flex items-center gap-2 whitespace-nowrap text-xs text-textWeak"] do
  toHtml cfg.label
  select_ ([name_ cfg.name, class_ "select select-xs w-auto cursor-pointer border-strokeWeak bg-bgBase max-md:min-h-11 max-md:text-base", hxTrigger_ "change"] <> swapTarget_ cfg.targetId (deleteParam "deferred" $ deleteParam cfg.name cfg.baseUrl))
    $ forM_ cfg.options
    $ \(value, label) -> option_ ([value_ value] <> [selected_ "" | value == cfg.current]) $ toHtml label


renderPaginationFooter :: Pagination -> Html ()
renderPaginationFooter pg = div_ [class_ "flex items-center justify-between max-md:flex-wrap max-md:gap-2 px-4 py-3", [__|on click from <button[data-hx-get]/> in me set list to closest <[id$="_page"]/> then if list call list.scrollIntoView()|]] do
  div_ [class_ "flex items-center gap-4"] do
    span_ [class_ "text-sm text-textWeak tabular-nums"] $ toHtml $ fmtInt startItem <> "-" <> fmtInt endItem <> " of " <> fmtInt pg.totalCount
    div_ [class_ "flex gap-1"] do
      navBtn "Previous page" "chevron-left" (pg.currentPage > 0) (mkUrl (pg.currentPage - 1) pg.perPage)
      navBtn "Next page" "chevron-right" (endItem < pg.totalCount) (mkUrl (pg.currentPage + 1) pg.perPage)
  div_ [class_ "max-md:hidden flex items-center gap-2"] do
    span_ [class_ "text-sm text-textWeak mr-2"] "Items per page"
    div_ [class_ "flex rounded-md border border-strokeWeak overflow-hidden"] $ forM_ [25, 50, 100] \pp ->
      button_ ([class_ $ "cursor-pointer px-3 py-1.5 text-sm font-medium transition-colors " <> if pp == pg.perPage then "bg-fillWeak text-textStrong" else "bg-bgRaised text-textWeak hover:bg-fillWeak", type_ "button"] <> if pp == pg.perPage then [] else pgAttrs (mkUrl 0 pp)) $ toHtml (show pp)
  where
    startItem = pg.currentPage * pg.perPage + 1
    endItem = min ((pg.currentPage + 1) * pg.perPage) pg.totalCount
    mkUrl page perPage = withQuery pg.baseUrl $ "page=" <> show page <> "&per_page=" <> show perPage
    pgAttrs url = [hxGet_ url, hxPushUrl_ "true"] <> morphTarget_ pg.targetId
    navBtn label icon enabled url = button_ ([Aria.label_ label, class_ $ "p-1.5 rounded border border-strokeWeak " <> if enabled then "hover:bg-fillWeak cursor-pointer" else "opacity-40 cursor-not-allowed", type_ "button"] <> if enabled then pgAttrs url else [disabled_ ""]) $ faSprite_ icon "regular" "w-4 h-4"


-- Column Builders

col :: Text -> (a -> Html ()) -> Column a
col name render =
  Column
    { name
    , render = \row -> let content = render row in if TL.null (TL.strip $ renderText content) then span_ [class_ "text-textDisabled"] "-" else content
    , attrs = []
    , sortField = Nothing
    , align = Nothing
    , headerExtra = Nothing
    }


withSort :: Text -> Column a -> Column a
withSort field column = column{sortField = Just field}


withAttrs :: [Attribute] -> Column a -> Column a
withAttrs as column = column{attrs = as}


-- | The column that takes the row's spare width: its content truncates rather than widening the table and pushing the other columns out of view.
fillCol :: Column a -> Column a
fillCol c = c{attrs = c.attrs <> [class_ " w-full min-w-64"], render = div_ [class_ "w-0 min-w-full"] . c.render}


withColHeaderExtra :: Html () -> Column a -> Column a
withColHeaderExtra h column = column{headerExtra = Just h}


-- | An info icon beside a header, so the label stays short and the meaning a hover or focus away.
headerHint_ :: Text -> Html ()
headerHint_ explanation =
  span_ [class_ "inline-flex cursor-help rounded-sm text-iconNeutral focus-visible:outline-2 focus-visible:outline-offset-2", tabindex_ "0", role_ "note", term "aria-label" explanation, data_ "tippy-content" explanation]
    $ faSprite_ "circle-info" "regular" "h-3 w-3"


-- Sorting Utilities

-- Parse sort param like "+name,-updated_at" into sort fields
-- Optionally takes field name overrides (e.g. [("name", ["first_name", "last_name"])])
parseSortParam :: Text -> Maybe [(Text, [Text])] -> [SortField]
parseSortParam sortP overridesM = concatMap parseField (T.splitOn "," sortP)
  where
    parseField txt = case T.uncons txt of
      Just ('+', f) -> fields f Asc
      Just ('-', f) -> fields f Desc
      _ -> []
    fields f order = map (`SortField` order) $ fromMaybe [f] (lookup (T.toLower f) =<< overridesM)


data FacetLayout = Plain | Collapsible


data FacetsConfig = FacetsConfig
  { elemId :: Text
  , extraClass :: Text
  , clear :: Maybe [Attribute]
  , content :: Maybe [FacetNode]
  , layout :: FacetLayout
  }


-- | Explorer's facet sidebar, also embedded by inventory tables and the host map.
sidebar_ :: FacetsConfig -> Html ()
sidebar_ cfg = case cfg.layout of
  Plain -> rail ""
  Collapsible -> details_ [class_ "w-68 shrink-0 max-lg:w-full lg:[&::details-content]:block lg:[&::details-content]:[content-visibility:visible]"] do
    summary_ [class_ "flex cursor-pointer list-none items-center gap-2 rounded px-2 py-2 text-xs font-semibold text-textStrong hover:bg-fillWeak lg:hidden [&::-webkit-details-marker]:hidden"] "Filters"
    rail " max-lg:w-full"
  where
    rail extra = div_ [class_ $ "facet-rail group/rail flex w-68 shrink-0 flex-col gap-2 text-sm text-textWeak max-md:w-full " <> cfg.extraClass <> extra, data_ "component" "facet-rail", id_ cfg.elemId] do
      searchInput_
        "sticky top-0 z-10 h-9 w-[calc(100%-1rem)] mx-2 bg-fillWeaker"
        "Search filters"
        [name_ "facet-search", filterInputAttr_ $ "#" <> cfg.elemId <> " :is(.facet-item,.facet-section)"]
      forM_ cfg.clear $ \attrs -> button_ ([type_ "button", class_ "hidden items-center justify-between rounded px-2 py-1.5 text-xs text-textBrand hover:bg-fillWeak group-has-[.facet-item_input:checked]/rail:flex"] <> attrs) $ "Clear all" >> faSprite_ "xmark" "regular" "h-3 w-3"
      div_ [class_ "facets-container"] $ maybe (div_ [class_ "px-1 py-4 text-xs italic text-textWeak"] "Filters are still being built for this project.") (mapM_ facetNode_) cfg.content


data FacetNode = FacetNode
  { label :: Text
  , path :: Maybe Text
  , expanded :: Bool
  , attrs :: [Attribute]
  , actions :: Maybe (Html ())
  , content :: FacetContent
  }


data FacetContent
  = FacetValues [FacetChoice] FacetOverflow
  | FacetChildren [FacetNode]
  | FacetLoading


facetNode_ :: FacetNode -> Html ()
facetNode_ node = do
  let grouped = case node.content of FacetValues{} -> False; FacetChildren{} -> True; FacetLoading -> True
  details_ ([class_ $ "facet-section block border-t border-strokeWeak [&[open]>summary_.facet-chevron]:rotate-0 " <> bool "" "facet-section-group" grouped, data_ "component" "facet-section"] <> node.attrs <> [open_ "" | node.expanded]) do
    summary_ [class_ "flex cursor-pointer list-none items-center gap-2 rounded px-2 py-2 text-textStrong hover:bg-fillWeak [&::-webkit-details-marker]:hidden"] do
      faSprite_ "chevron-down" "regular" "facet-chevron h-2.5 w-2.5 shrink-0 -rotate-90 transition-transform"
      div_ [class_ "flex min-w-0 flex-1 items-center justify-between gap-2"] do
        span_ ([class_ $ "truncate text-sm " <> bool "font-normal" "font-medium" grouped] <> [term "data-tippy-content" p | p <- maybeToList node.path]) $ toHtml node.label
        forM_ node.actions $ \actions -> div_ [class_ "inline-block", [__|on click halt the event's bubbling|]] actions
    case node.content of
      FacetChildren children -> div_ [class_ "facets-container"] $ mapM_ facetNode_ children
      FacetLoading -> div_ [class_ "facet-group-loader htmx-indicator flex h-8 items-center justify-center"] $ loadingIndicator_ LdXS LdSpinner
      FacetValues choices overflow -> div_ [class_ "facet-values pl-5 pr-1 mb-1 space-y-1"] do
        let (visible, hidden) = splitAt facetHeadCount choices
            moreLabel = "+ More (" <> prettyPrintCount (length hidden) <> ")"
        if null choices
          then div_ [class_ "facet-empty px-1 py-1 text-xs italic text-textWeak"] "no values in window"
          else forM_ visible facetChoice_
        unless (null hidden) $ case overflow of
          ExpandValues -> facetTail_ False hidden
          FetchValues attrs -> div_ [class_ "facet-tail"] $ button_ ([type_ "button", class_ "facet-more text-textBrand text-xs px-1 py-0.5 cursor-pointer hover:underline"] <> attrs) $ toHtml moreLabel


facetTail_ :: Bool -> [FacetChoice] -> Html ()
facetTail_ expanded choices = details_ ([class_ "facet-tail group/tail"] <> [open_ "" | expanded]) do
  summary_ [class_ "list-none cursor-pointer text-textBrand text-xs px-1 py-0.5 hover:underline focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-strokeBrand-strong"] do
    span_ [class_ "group-open/tail:hidden"] $ toHtml $ "+ More (" <> count <> ")"
    span_ [class_ "hidden group-open/tail:inline"] $ toHtml $ "− Less (" <> count <> ")"
  div_ [class_ "space-y-1"] $ mapM_ facetChoice_ choices
  where
    count = prettyPrintCount $ length choices


-- | Local inventories expand in place; Explorer fetches the tail lazily.
data FacetOverflow = ExpandValues | FetchValues [Attribute]


-- | The initial field and its lazy tail must use the same cutoff.
facetHeadCount :: Int
facetHeadCount = 5


data FacetChoice = FacetChoice
  { label :: Text
  , multiSelect :: Bool
  , inputAttrs :: [Attribute]
  , marker :: Maybe (Html ())
  , count :: Maybe Text
  }


facetChoice_ :: FacetChoice -> Html ()
facetChoice_ choice = label_ [class_ "facet-item flex min-h-7 cursor-pointer items-center justify-between gap-2 rounded px-2 py-1 hover:bg-fillWeak max-md:min-h-9", data_ "component" "facet-option"] do
  div_ [class_ "flex min-w-0 flex-1 items-center gap-2"] do
    input_ $ [type_ $ bool "radio" "checkbox" choice.multiSelect, class_ $ bool "radio radio-xs max-md:radio-sm" "checkbox checkbox-xs max-md:checkbox-sm" choice.multiSelect] <> choice.inputAttrs
    sequence_ choice.marker
    span_ [class_ "facet-value truncate text-xs", term "data-tippy-content" choice.label] $ toHtml choice.label
  forM_ choice.count $ \n -> span_ [class_ "facet-count shrink-0 text-xs tabular-nums text-textWeak"] $ toHtml n
