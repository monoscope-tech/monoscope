module Utils (
  shellQuote,
  safeScrapeUrl,
  registrableDomain,
  inferWorkDomain,
  companyOf,
  suggestProjectName,
  sameOrigin,
  safeRedirect,
  internalAddress,
  addressIn,
  scriptJson,
  constEqText,
  hmacSha256,
  hmacSha256Hex,
  freshWebhookTimestamp,
  Icon (..),
  lookupIcon,
  queryStringFrom,
  classifyUserAgent,
  sinceWindows,
  onpointerdown_,
  jsonValueToHtmlTree,
  truncateMiddle,
  truncateText,
  JSONHttpApiData (..),
  copyToClipboardAttr_,
  faSprite_,
  faSymbolDefs_,
  faUse_,
  LoadingSize (..),
  LoadingType (..),
  loadingIndicator_,
  reloadSpinner_,
  loadingIndicatorWith_,
  htmxIndicator_,
  htmxOverlayIndicator_,
  lookupValueText,
  formatUTC,
  isoT,
  hostPath,
  formatUTCMicros,
  fmtDate,
  encodeText,
  lookupVecTextByKey,
  lookupVecNonEmptyText,
  lookupVecBy,
  deleteParam,
  unwrapJsonPrimValue,
  listToIndexHashMap,
  b64ToJson,
  FreeTierStatus (..),
  freeTierUsageBanner,
  freeTierUsageStatus,
  isDemoAndNotSudo,
  escapedQueryPartial,
  displayTimestamp,
  utcTimeToNanoseconds,
  getDurationNSMS,
  countNoun,
  toUriStr,
  toXXHash,
  getServiceColors,
  serviceFillColor,
  -- Hex color mapping for ECharts server-side rendering
  getSeriesColorHex,
  nestedJsonFromDotNotation,
  mergeDotNotation,
  prettyPrintCount,
  tokenFlow,
  fmtInt,
  formatFixedCommas,
  formatWithCommas,
  formatBytes,
  showFFloat',
  sanitizeBackendError,
  extractMessageFromLog,
  nonEmptyT,
  kqlQuoted,
  -- Fill color helpers
  statusFillColorText,
  methodFillColor,
  levelFillColor,
  replaceAllFormats,
  truncateHour,
  formatOffset,
  navTabAttrs,
  dashboardContentNavAttrs,
  dashboardSwapTarget,
  DashboardSwap (..),
  navTabStrip_,
  TabStrip (..),
  uiToggle_,
  popoverTrigger_,
  popoverPanel_,
  fieldMenuPanel_,
  drawerLoadAttrs_,
  drawerRowAttrs_,
  renderMarkdown,
  sanitizeMarkdownHtml,
  renderMarkdownToc,
  renderMarkdownTocWithPrefix,
  textOnlyHtml,
  jsonToMap,
  fieldContextMenuItems_,
  fieldMenuActions,
  FieldAction (..),
  FieldMenuCtx (..),
  renderSummaryTags,
  summaryWords,
  parseSummaryEl,
  renderSummaryElements,
  summaryForDetailView,
  calculateCycleStartDate,
  retentionHorizon,
  usageSettleTime,
  usageWindowStart,
  -- Store-safe text and JSON for PG `jsonb` and TimeFusion ingest paths.
  scrubNulText,
  storableJson,
  FormWithOptional (..),
)
where

import Commonmark qualified as Markdown
import Commonmark.Blocks qualified as MarkdownBlocks
import Commonmark.Extensions (gfmExtensions)
import Commonmark.Tag qualified as MarkdownTag
import Commonmark.TokParsers (symbol)
import Data.Aeson as AE
import Data.Aeson.Extra.Merge (lodashMerge)
import Data.Aeson.Key qualified as AEK
import Data.Aeson.KeyMap qualified as AEKM
import Data.Aeson.Types qualified as AET
import Data.Char (isAlpha, isAlphaNum, isDigit, isHexDigit)
import Data.Default (Default (..))
import Data.Digest.XXHash (xxHash)
import Data.HashMap.Strict qualified as HM
import Data.HashSet qualified as HS
import Data.IP qualified as IP
import Data.List (lookup)
import Data.Scientific (toRealFloat)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.Lazy.Builder qualified as TLB
import Data.Time (addUTCTime, defaultTimeLocale, parseTimeM)
import Data.Time.Calendar (fromGregorian, toGregorian)
import Data.Time.Clock (NominalDiffTime, UTCTime (..), secondsToDiffTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Time.Format (FormatTime, formatTime)
import Data.Time.LocalTime (timeOfDayToTime, timeToTimeOfDay)
import Data.Vector qualified as V
import GHC.Generics (Rep)
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)
import Lucid
import Lucid.Aria qualified as Aria
import Lucid.Htmx (hxBoost_, hxGet_, hxIndicator_, hxPushUrl_, hxSelect_, hxSwap_, hxTarget_, hxVals_)
import Lucid.Hyperscript (__)
import Lucid.Svg qualified as Svg
import Models.Projects.Projects qualified as Projects
import NeatInterpolation (text)
import Network.HTTP.Types (urlEncode)
import Network.HTTP.Types.URI qualified as URI
import Network.URI (escapeURIString, isUnescapedInURI, parseURI, uriPort, uriRegName)
import Numeric (showFFloat, showHex)
import Pkg.CLIFormat (parseSummaryEl)
import Pkg.DeriveUtils (embedIconEntries)
import Pkg.IngestBudget qualified as IngestBudget
import Pkg.Parser.Expr (kqlQuoted)
import Relude hiding (notElem)
import Relude.Extra.Tuple (toSnd)
import Servant hiding ((:>))
import Text.HTML.SanitizeXSS (balanceTags, clearTags, filterTags, safeTagName, safeTagsCustom, sanitizeAttribute)
import Text.MMark qualified as MMark
import Text.MMark.Extension qualified as MExt
import Text.Parsec qualified as Parsec
import Text.Printf (printf)
import Text.Regex.TDFA ((=~))
import Text.URI qualified as URI
import Web.FormUrlEncoded (Form (..), FromForm (..), defaultFormOptions, genericFromForm)
import Web.Internal.FormUrlEncoded (GFromForm)
import "base16-bytestring" Data.ByteString.Base16 qualified as B16
import "base64" Data.ByteString.Base64 qualified as B64
import "crypton" Crypto.Hash (SHA256)
import "crypton" Crypto.MAC.HMAC qualified as HMAC
import "ram" Data.ByteArray qualified as BA


escapedQueryPartial :: Text -> Text
escapedQueryPartial = toText . escapeURIString isUnescapedInURI . toString


-- | One POSIX shell word, whatever it holds.
--
-- >>> putTextLn $ shellQuote "it's $HOME"
-- 'it'\''s $HOME'
shellQuote :: Text -> Text
shellQuote t = "'" <> T.replace "'" "'\\''" t <> "'"


-- | Drop empty text so \"\" and Nothing collapse to one absent case.
nonEmptyT :: Maybe Text -> Maybe Text
nonEmptyT = mfilter (not . T.null)


onpointerdown_ :: Text -> Attribute
onpointerdown_ = term "onpointerdown"


-- | Field-label context for the shared context menu. 'StaticField' bakes the
-- field key (bold) and an optional display value into labels (inline log-item
-- tree, facet menu). 'DynamicField' renders @.ctx-key@/@.ctx-val@ placeholders
-- filled at click time by the LogItemMenuable behavior (cloned-template menu,
-- where the field isn't known until a pill is clicked).
data FieldMenuCtx = StaticField Text (Maybe Text) | DynamicField


-- | Actions in the shared field context menu, rendered in the order given;
-- 'FDivider' draws a separator. Every action reads the field from the nearest
-- @data-field-path@/@data-field-value@ ancestor, so callers must set those on an
-- enclosing element (or, for the cloned template, on the clicked pill).
data FieldAction
  = FCopyValue
  | FCopyKeyValue
  | FCopyField
  | FFilter
  | FExclude
  | FReplaceFilter
  | FGroupBy
  | FViewPatterns
  | FAddColumn
  | FDivider


-- | The full field-menu action list (Datadog order), shared by the inline
-- log-item tree and the cloned-template pill menu so the two can't drift.
fieldMenuActions :: [FieldAction]
fieldMenuActions =
  [ FCopyValue
  , FCopyKeyValue
  , FDivider
  , FFilter
  , FExclude
  , FReplaceFilter
  , FGroupBy
  , FViewPatterns
  , FDivider
  , FAddColumn
  ]


-- | Datadog-style shared context menu for log/trace/facet field actions. Single
-- source of truth for the log-item, cloned-template, and facet menus.
fieldContextMenuItems_ :: Monad m => FieldMenuCtx -> [FieldAction] -> HtmlT m ()
fieldContextMenuItems_ ctx = traverse_ \case
  FCopyValue -> copyItem_ "Copy value" valTip "(closest @data-field-value)"
  FCopyKeyValue -> copyItem_ "Copy key == value" kvTip "(closest @data-field-path) + ' == ' + (closest @data-field-value)"
  FCopyField -> copyItem_ "Copy field" keyTip "(closest @data-field-path)"
  FFilter -> menuItem_ "filter" ("Filter by " <> keyVal_) kvTip $ onpointerdown_ "filterByField(event, 'Eq')"
  FExclude -> menuItem_ "filter-circle-xmark" ("Exclude " <> keyVal_) kvTip $ onpointerdown_ "filterByField(event, 'NotEq')"
  FReplaceFilter -> menuItem_ "arrow-rotate-left" ("Replace filter with " <> keyVal_) kvTip $ onpointerdown_ "filterByField(event, 'Replace')"
  FGroupBy ->
    menuItem_
      "layer-group"
      (span_ [class_ "gb-verb", term "hx-live:text" "['summarize', 'by', this.closest('[data-field-path]')?.dataset.fieldPath?.toLowerCase()].every(s => (document.querySelector('#filterElement')?.getValue?.().toLowerCase() ?? '').includes(s)) ? 'Remove group by ' : 'Group by '"] "Group by " <> key_)
      keyTip
      [__|on click set qb to document.querySelector('query-builder') if qb call qb.toggleGroupByField(closest @data-field-path) end|]
  FViewPatterns -> menuItem_ "chart-simple" ("Show patterns for " <> key_) keyTip $ onpointerdown_ "viewFieldPatterns(event.target.closest('[data-field-path]').dataset.fieldPath)"
  FAddColumn ->
    -- Label reflects current state; refreshed when the popover opens (by which point the
    -- <log-list> element has upgraded — refreshing on `init` raced its upgrade and threw).
    -- Guard on the method too, so a stray early `toggle` can't call a not-yet-upgraded element.
    menuItem_
      "table-columns"
      (span_ [class_ "col-verb"] "Add column for " <> key_)
      keyTip
      [__|
        on toggle from closest <[popover]/>
            if #resultTable and #resultTable.isColumnOnTable
              if #resultTable.isColumnOnTable(closest @data-field-path)
                set innerHTML of first <.col-verb/> in me to 'Remove column for '
              else
                set innerHTML of first <.col-verb/> in me to 'Add column for '
              end
            end
        on click
            if #resultTable and #resultTable.toggleColumnOnTable
              if #resultTable.toggleColumnOnTable(closest @data-field-path)
                set innerHTML of first <.col-verb/> in me to 'Remove column for '
              else
                set innerHTML of first <.col-verb/> in me to 'Add column for '
              end
            end
      |]
  FDivider -> li_ [class_ "pointer-events-none"] $ div_ [class_ "border-t border-strokeWeak my-1 -mx-2"] ""
  where
    -- Full (untruncated) key/value for tooltips; the label shows a shortened form.
    (keyTip, valTxtM) = case ctx of StaticField k v -> (k, v); DynamicField -> ("", Nothing)
    valTip = fromMaybe "" valTxtM
    kvTip = keyTip <> maybe "" (" == " <>) valTxtM
    key_ = b_ [class_ "ctx-key font-semibold text-textStrong"] $ case ctx of
      StaticField k _ -> toHtml k
      DynamicField -> "field"
    val_ = span_ [class_ "ctx-val"] $ maybe "value" (toHtml . truncateMiddle 52) valTxtM
    keyVal_ = key_ <> span_ [class_ "text-textWeak"] " == " <> val_
    -- Clipboard items differ only in the expression copied; `halt` stops the click
    -- reaching an enclosing <label for> (facet-section collapse header).
    copyItem_ label tip expr =
      menuItem_ "copy" label tip
        $ term
          "_"
          [text|on click if 'clipboard' in window.navigator then
            call navigator.clipboard.writeText($expr)
            send successToast(value:['Copied to Clipboard']) to <body/>
            halt
          end|]
    -- w-full so the item fills the fixed-width menu; the label then shrinks
    -- (min-w-0) and truncates instead of widening the menu / scrolling it.
    -- @tip@ (full key/value) becomes a native `title` tooltip so the truncated text
    -- is recoverable on hover.
    -- button, not a href-less <a>: these are actions, and an anchor without href is
    -- neither focusable nor Enter-activatable, so the whole field menu was
    -- mouse-only. type=button because the log explorer menu lives inside a form.
    menuItem_ icon labelHtml tip action =
      li_ $ button_ ([type_ "button", class_ "flex gap-2 items-center flex-nowrap w-full", action] <> [term "title" tip | not (T.null tip)]) do
        faSprite_ icon "regular" "w-4 h-4 text-iconNeutral shrink-0"
        span_ [class_ "truncate min-w-0"] labelHtml


-- | Cut to @n@ characters, marking the cut.
--
-- >>> map (`truncateText` "abcdef") [3, 6]
-- ["abc\8230","abcdef"]
truncateText :: Int -> Text -> Text
truncateText n t = if T.length t > n then T.take n t <> "…" else t


-- | Middle-truncate a display string to at most @n@ chars (keeps head + tail),
-- e.g. @k6NOL5dPP3Yzy9ZD…pI/B@ — for showing long values in menu labels.
--
-- >>> truncateMiddle 20 "k6NOL5dPP3Yzy9ZDaWq0pI/B"
-- "k6NOL5dPP3Yzy9\8230\&0pI/B"
-- >>> truncateMiddle 20 "short"
-- "short"
--
-- The ellipsis plus the kept tail is 6 characters, so @n@ below that cannot be met by
-- middle-truncation; it degrades to a plain head-truncation rather than returning
-- something longer than @n@, which the unguarded arithmetic used to do:
--
-- >>> map (\n -> truncateMiddle n "abcdefghij") [0, 3, 6, 7]
-- ["","abc","abcdef","a\8230fghij"]
-- >>> all (\n -> T.length (truncateMiddle n "abcdefghij") <= max 0 n) [0 .. 12]
-- True
truncateMiddle :: Int -> Text -> Text
truncateMiddle n t
  | T.length t <= n = t
  | n <= 6 = T.take n t
  | otherwise = T.take (n - 6) t <> "…" <> T.takeEnd 5 t


-- | Click-to-copy for the value of the JS expression @valueExpr@: flashes
-- @.copy-success@ on the trigger and raises the success toast with @msg@.
copyToClipboardAttr_ :: Text -> Text -> Attribute
copyToClipboardAttr_ valueExpr msg = term "hx-on:click" $ "navigator.clipboard.writeText(" <> valueExpr <> "); this.classList.add('copy-success'); setTimeout(() => this.classList.remove('copy-success'), 1500); htmx.trigger(document.body, 'successToast', {value: ['" <> msg <> "']})"


-- | Render a Font Awesome icon embedded at compile time from
-- static/public/assets/svgs/fa-sprites/{regular,solid}.svg. The first arg is
-- the symbol id (e.g. "bucket"). Adding a symbol to either source sheet causes
-- this module to be recompiled via 'qAddDependentFile'.
faSprite_ :: Monad m => Text -> Text -> Text -> HtmlT m ()
faSprite_ mIcon faType classes = case lookupIcon faType mIcon of
  Nothing -> svg_ baseAttributes pass
  Just icon ->
    svg_ (baseAttributes <> [term "viewBox" icon.viewBox])
      -- Symbol-level presentation attributes must remain closer to the paths
      -- than the outer `.icon` CSS. In particular, `.icon { fill: currentColor }`
      -- must not override a source symbol's `fill="none"`.
      $ Svg.g_ (map (uncurry term) icon.attributes)
      $ toHtmlRaw icon.body
  where
    -- Preserve the requested box even for a bad/dynamic icon name. This matches
    -- external <use>'s failure mode and prevents an unknown icon shifting layout.
    baseAttributes =
      [ class_ $ "icon " <> classes
      , term "width" "1em"
      , term "height" "1em"
      ]


-- | Emit each icon once as a @\<symbol\>@, for pages that repeat the same few icons per row.
--
-- 'faSprite_' inlines an icon's paths at every call site, which is right for a page that shows
-- an icon once or twice and wrong for a table: the metrics datapoints tab renders three badge
-- icons per row over ~540 rows and spends 886 KB — 17% of a 5.1 MB document — on 1,912 copies
-- of seventeen kilobytes of unique path data. Pair this with 'faUse_': define once near the
-- top of the page, reference per row.
--
-- Same-document @\<use\>@, not the sprite file: a reference into another document renders in a
-- shadow tree the page's CSS cannot reach, which is what @.icon { fill: currentColor }@ needs.
-- The @\<g\>@ carrying the symbol's own presentation attributes is kept inside the symbol for
-- the same reason it is kept inside the @\<svg\>@ in 'faSprite_'.
--
-- __The defs must be emitted by the same component that uses them.__ Same-document @\<use\>@
-- resolves against the document it lands in, and an htmx fragment is swapped into a page whose
-- shell this render never saw — so hoisting the defs into 'Pages.BodyWrapper.bodyWrapper' and
-- calling 'faUse_' from a shared row helper would render nothing at all in every fragment
-- response. Keep both halves inside one renderer, as 'Pages.Telemetry.dataPointsPage' does.
-- That is also why this is not a drop-in replacement for 'faSprite_' everywhere: it pays off
-- where one renderer repeats a few icons many times, and costs bytes anywhere else.
faSymbolDefs_ :: Monad m => [(Text, Text)] -> HtmlT m ()
faSymbolDefs_ icons =
  svg_ [term "aria-hidden" "true", style_ "display:none"]
    $ forM_ icons \(name, faType) ->
      whenJust (lookupIcon faType name) \icon ->
        term "symbol" [id_ (faSymbolId name faType), term "viewBox" icon.viewBox]
          $ Svg.g_ (map (uncurry term) icon.attributes)
          $ toHtmlRaw icon.body


-- | Reference an icon defined by 'faSymbolDefs_'. Same attributes 'faSprite_' emits, so the
-- two are interchangeable at a call site as long as the icon was defined on the page.
faUse_ :: Monad m => Text -> Text -> Text -> HtmlT m ()
faUse_ name faType classes =
  svg_ [class_ $ "icon " <> classes, term "width" "1em", term "height" "1em"]
    $ term "use" [term "href" ("#" <> faSymbolId name faType)] pass


faSymbolId :: Text -> Text -> Text
faSymbolId name faType = "fa-" <> faType <> "-" <> name


-- | Type-safe loading indicator size
data LoadingSize = LdXS | LdSM | LdMD | LdLG deriving (Eq, Show)


-- | Type-safe loading indicator type
data LoadingType = LdDots | LdSpinner | LdRing deriving (Eq, Show)


loadingSizeClass :: LoadingSize -> Text
loadingSizeClass = \case LdXS -> "xs"; LdSM -> "sm"; LdMD -> "md"; LdLG -> "lg"


loadingTypeClass :: LoadingType -> Text
loadingTypeClass = \case LdDots -> "dots"; LdSpinner -> "spinner"; LdRing -> "ring"


-- | Accessible loading indicator with screen reader support
-- Tailwind safelist: class_ "loading loading-dots loading-spinner loading-ring loading-xs loading-sm loading-md loading-lg"
loadingIndicator_ :: Monad m => LoadingSize -> LoadingType -> HtmlT m ()
loadingIndicator_ size typ = loadingIndicatorWith_ size typ ""


-- | The app's reload/update mark: shown while existing content refreshes. Caller supplies
-- the wrapper that reveals it. (@loading-*@ above stands in for content not there yet.)
reloadSpinner_ :: Monad m => HtmlT m ()
reloadSpinner_ = faSprite_ "spinner" "regular" "w-4 h-4 animate-spin"


-- | Loading indicator with extra classes for custom styling
loadingIndicatorWith_ :: Monad m => LoadingSize -> LoadingType -> Text -> HtmlT m ()
loadingIndicatorWith_ size typ extraClasses = span_ [class_ $ "loading loading-" <> loadingTypeClass typ <> " loading-" <> loadingSizeClass size <> memptyIfFalse (not $ T.null extraClasses) (" " <> extraClasses), role_ "status", Aria.label_ "Loading"] ""


htmxIndicator_ :: Monad m => Text -> LoadingSize -> HtmlT m ()
htmxIndicator_ elId size =
  span_ [id_ elId, class_ $ "htmx-indicator loading loading-dots loading-" <> loadingSizeClass size, role_ "status", Aria.label_ "Loading"] ""


htmxOverlayIndicator_ :: Monad m => Text -> HtmlT m ()
htmxOverlayIndicator_ elId = span_ [id_ elId, class_ "htmx-indicator query-indicator absolute loading left-1/2 -translate-x-1/2 loading-dots z-10 top-10", role_ "status", Aria.label_ "Loading"] ""


-- | Drop @key@ (and its value) from a URL's query string, keeping the remainder a valid
-- query — a leading @&@ is promoted back to @?@ when the original @?@ was the one removed.
--
-- >>> deleteParam "filter" "/x?filter=old&sort=name"
-- "/x?sort=name"
-- >>> deleteParam "sort" "/x?filter=old&sort=name"
-- "/x?filter=old"
-- >>> deleteParam "period" "/x?filter=old"
-- "/x?filter=old"
-- >>> deleteParam "type" "/x?filter=old&type[]=api_change"
-- "/x?filter=old"
--
-- KNOWN LIMIT: the match is not anchored at a parameter boundary, so a key that is a
-- prefix of another parameter corrupts the URL. Not reachable today — the only keys used
-- are @filter@ and @period@, and no route declares a query parameter starting with
-- either — but a future @?filters=@ or @?period_days=@ would trigger it:
--
-- >>> deleteParam "page" "/x?a=1&pageSize=3"
-- "/x?a=1Size=3"
deleteParam :: Text -> Text -> Text
deleteParam key url
  | needle == "" = url
  | otherwise = fixQueryStart $ T.replace needle "" url
  where
    needle = url =~ reg :: Text
    -- Handle &key=, ?key= and servant's list form key[]=
    reg = "&" <> key <> "(\\[\\])?(=[^&]*)?|\\?" <> key <> "(\\[\\])?(=[^&]*)?" :: Text
    -- If result has path&remaining (no ?), fix to path?remaining
    fixQueryStart t = case T.breakOn "&" t of
      (before, after) | not (T.null after) && not ("?" `T.isInfixOf` before) -> before <> "?" <> T.drop 1 after
      _ -> t


-- | Collapse numeric path segments to @[*]@ so array indices don't fragment a JSON field
-- path into one path per index.
--
-- >>> replaceNumbers "response_body.0.completed"
-- "response_body[*].completed"
replaceNumbers :: Text -> Text
replaceNumbers input = T.replace ".[*]" "[*]" $ T.intercalate "." (map replaceDigitPart parts)
  where
    parts = T.splitOn "." input
    replaceDigitPart part
      | T.all isDigit part = "[*]"
      | otherwise = T.concatMap (\ch -> if isDigit ch then "[*]" else one ch) part


b64ToJson :: Text -> AE.Value
b64ToJson b64Text =
  fromRight (AE.object []) $ AE.eitherDecodeStrict $ fromRight "{}" $ B64.decodeBase64Untyped $ encodeUtf8 b64Text


-- | Leaves carry only data attributes; the field menu is the shared
-- #log-item-context-menu-tmpl, cloned on demand by the single delegated
-- FieldMenuDelegate listener on the container (BodyWrapper). Rendering a static
-- menu per leaf put thousands of nodes and hundreds of listeners into every
-- detail panel, which accumulated into a browser freeze across repeated opens.
jsonValueToHtmlTree :: AE.Value -> Maybe Text -> Html ()
jsonValueToHtmlTree val pathM = do
  div_
    [ class_ "p-2 rounded-lg bg-fillWeaker border w-full json-tree-container monospace text-sm leading-6"
    , term "data-reqjson" json
    , [__|install FieldMenuDelegate|]
    ]
    do
      div_ [class_ "w-full flex flex-wrap items-center gap-x-4 gap-y-1 whitespace-nowrap text-xs mb-2"] do
        -- One toggle button: collapse state (checked = collapsed) is bulk-written to every
        -- node's .tree-toggle — imperative by nature (CSS can't write another element's
        -- checked state). The label is CSS: both spans render, .collapsed picks one.
        when hasChildren $ button_
          [ class_ "group/coll flex items-center gap-1 cursor-pointer"
          , term "hx-on:click" "const c = this.classList.toggle('collapsed'); this.closest('.json-tree-container').querySelectorAll('.tree-toggle').forEach(t => t.checked = c)"
          ]
          do
            span_ [class_ "underline group-[.collapsed]/coll:hidden"] "Collapse all"
            span_ [class_ "underline hidden group-[.collapsed]/coll:inline"] "Expand all"
            faSprite_ "expand" "regular" "w-2 h-2"

        -- The JSON payload lives once on the container; both buttons read it from there.
        button_
          [ class_ "flex items-center gap-1 cursor-pointer"
          , copyToClipboardAttr_ "this.closest('.json-tree-container').dataset.reqjson" "Json copied to clipboard"
          ]
          do
            span_ [class_ "underline"] "Copy json"
            faSprite_ "copy" "regular" "w-2 h-2"

        button_
          [ class_ "flex items-center gap-1 cursor-pointer"
          , onclick_ "window.downloadJson(event)"
          ]
          do
            span_ [class_ "underline"] "Download json"
            faSprite_ "download-f" "regular" "w-2 h-2"
      jsonValueToHtmlTree' (fromMaybe "" pathM, "", val)
  where
    json = encodeText val
    hasChildren = case val of AE.Object o -> not (AEKM.null o); AE.Array a -> not (V.null a); _ -> False
    jsonValueToHtmlTree' (path, key, AE.Object v) = renderParentType "{" "}" key (length v) (AEKM.toAscList v & mapM_ (\(kk, vv) -> jsonValueToHtmlTree' (path <> "." <> key, AEK.toText kk, vv)))
    jsonValueToHtmlTree' (path, key, AE.Array v) = renderParentType "[" "]" key (length v) (V.iforM_ v \i item -> jsonValueToHtmlTree' (path <> "." <> key, T.show i, item))
    jsonValueToHtmlTree' (path, key, value) = do
      let fullFieldPath = if T.isSuffixOf "[*]" path then path else path <> "." <> key
          fullFieldPath' = fromMaybe fullFieldPath $ T.stripPrefix ".." fullFieldPath
          dfPath = replaceNumbers $ if isJust pathM then T.replace ".." "." fullFieldPath' else fullFieldPath'
          dfVal = unwrapJsonPrimValue False value
      -- Styling for these three is in tailwind.css, not inline: a panel emits hundreds of
      -- leaves and server render time is ~2ms per KB of HTML, so the repeated utility
      -- strings were per-click latency. (The old inline `hover:bg-fillBrandWeak` was also
      -- a no-op — no such token; the CSS rule uses --color-fillBrand-weak.)
      div_
        [ class_ "log-item-field-parent"
        , term "data-field-path" dfPath
        , term "data-field-value" dfVal
        ]
        $ button_
          [type_ "button", class_ "log-item-field-anchor"]
          do
            unless (T.null key) do
              span_ $ toHtml key
              span_ [class_ "text-textBrand"] ":"
            span_ [class_ "log-item-field-value", term "data-field-path" fullFieldPath'] $ toHtml dfVal

    -- Collapse state is a hidden checkbox toggled by the label (no JS): CSS collapses the
    -- node via `.log-item-with-children:has(> label > .tree-toggle:checked)`. Checked = collapsed.
    renderParentType :: Text -> Text -> Text -> Int -> Html () -> Html ()
    renderParentType opening closing key count child = div_ [class_ "log-item-with-children"] do
      label_ [class_ "inline-block items-center cursor-pointer"] do
        uiToggle_ $ [class_ "tree-toggle sr-only"] <> [checked_ | count == 0]
        faSprite_ "chevron-right" "regular" "log-item-tree-chevron"
        span_ [] $ toHtml $ if key == "" then opening else key <> ": " <> opening
      div_ [class_ "pl-5 children "] do
        span_ [class_ "tree-children-count"] $ toHtml $ T.show count
        div_ [class_ "tree-children"] child
      span_ [class_ "pl-5 closing-token"] $ toHtml closing


unwrapJsonPrimValue :: Bool -> AE.Value -> Text
unwrapJsonPrimValue stripped = \case
  AE.Bool b -> bool "false" "true" b
  AE.String v -> if stripped then v else "\"" <> v <> "\""
  AE.Number v -> T.show v
  AE.Null -> "null"
  AE.Object _ -> "{..}"
  AE.Array items -> "[" <> T.show (length items) <> "]"


-- | Key-indexed vector lookup via a column-index map: decode the keyed element via FromJSON.
lookupVecBy :: AE.FromJSON a => V.Vector AE.Value -> HM.HashMap Text Int -> Text -> Maybe a
lookupVecBy vec colIdxMap key = HM.lookup key colIdxMap >>= (vec V.!?) >>= AET.parseMaybe AE.parseJSON


lookupVecTextByKey :: V.Vector AE.Value -> HM.HashMap Text Int -> Text -> Maybe Text
lookupVecTextByKey = lookupVecBy


-- | 'lookupVecTextByKey' treating an empty cell as absent. The row matrix spells
-- a missing @parent_id@\/@trace_id@ as @""@ as often as @null@, so every caller
-- that walks the trace tree wants this rather than the raw text.
lookupVecNonEmptyText :: V.Vector AE.Value -> HM.HashMap Text Int -> Text -> Maybe Text
lookupVecNonEmptyText v m k = nonEmptyT (lookupVecBy v m k)


lookupValueText :: AE.Value -> Text -> Maybe Text
lookupValueText val key = case val of
  AE.Object obj | Just (AE.String textValue) <- AEKM.lookup (AEK.fromText key) obj -> Just textValue
  _ -> Nothing


listToIndexHashMap :: Hashable a => [a] -> HM.HashMap a Int
listToIndexHashMap list = HM.fromList $ zip list [0 ..]


utcTimeToNanoseconds :: UTCTime -> Integer
utcTimeToNanoseconds = round . (* 1e9) . utcTimeToPOSIXSeconds


-- | A count with its noun, pluralized and comma-formatted.
--
-- >>> map (`countNoun` "view") [1 :: Int, 3, 12500]
-- ["1 view","3 views","12,500 views"]
countNoun :: Integral n => n -> Text -> Text
countNoun n noun = fmtInt n <> " " <> noun <> bool "s" "" (n == 1)


-- | Nanoseconds as a one-decimal human duration; minutes spell @min@ so they cannot be
-- read as milli beside @ms@, and long sessions roll into hours and days.
--
-- >>> map getDurationNSMS [1500, 2500000, 90000000000, 5400000000000, 180000000000000]
-- ["1.5 \181s","2.5 ms","1.5 min","1.5 h","2.1 d"]
getDurationNSMS :: Integer -> Text
getDurationNSMS duration = toText @String $ printf "%.1f %s" (d / scale) unit
  where
    d = fromIntegral @_ @Double duration
    (scale, unit) = fromMaybe (1, "ns" :: String) $ find ((<= d) . fst) [(8.64e13, "d"), (3.6e12, "h"), (6e10, "min"), (1e9, "s"), (1e6, "ms"), (1e3, "µs")]


displayTimestamp :: Text -> Text
displayTimestamp inputDateString =
  maybe T.empty (fmtDate "%b %d %H:%M") (parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" (toString inputDateString) :: Maybe UTCTime)


formatUTC :: UTCTime -> Text
formatUTC = fmtDate "%Y-%m-%dT%H:%M:%S%QZ"


-- | ISO-8601 to whole seconds — the spelling @from@\/@to@ query params and the
-- time picker round-trip. Three modules had their own copy of this format string.
--
-- >>> import Data.Time (UTCTime (UTCTime), fromGregorian)
-- >>> isoT (UTCTime (fromGregorian 2026 1 2) 3661.5)
-- "2026-01-02T01:01:01Z"
isoT :: FormatTime t => t -> Text
isoT = fmtDate "%FT%TZ"


-- | ISO-8601 with fixed 6-digit (microsecond) fractional seconds.
formatUTCMicros :: UTCTime -> Text
formatUTCMicros = fmtDate "%Y-%m-%dT%H:%M:%S%6QZ"


-- | Format any time value with a strftime-style pattern.
fmtDate :: FormatTime t => String -> t -> Text
fmtDate f = toText . formatTime defaultTimeLocale f


-- | Join the configured @HOST_URL@ to a path with exactly one separating slash,
-- whichever way either side is spelled. @HOST_URL@ carries a trailing slash in
-- practice (@https://app.monoscope.tech/@), so sites that wrote @hostUrl <> "/p/"@
-- emitted a double slash while sites that wrote @hostUrl <> "p/"@ depended on that
-- trailing slash being present. Neither spelling is safe on its own; use this instead.
--
-- >>> hostPath "https://app.monoscope.tech/" "p/abc"
-- "https://app.monoscope.tech/p/abc"
-- >>> hostPath "https://app.monoscope.tech" "/p/abc"
-- "https://app.monoscope.tech/p/abc"
-- >>> hostPath "https://app.monoscope.tech/" "/p/abc"
-- "https://app.monoscope.tech/p/abc"
-- >>> hostPath "https://app.monoscope.tech" ""
-- "https://app.monoscope.tech/"
hostPath :: Text -> Text -> Text
hostPath host path = T.dropWhileEnd (== '/') host <> "/" <> T.dropWhile (== '/') path


-- | Equality whose time does not depend on where the inputs differ: for secrets and signatures.
constEqText :: Text -> Text -> Bool
constEqText a b = BA.constEq (encodeUtf8 @Text @ByteString a) (encodeUtf8 @Text @ByteString b)


-- | Raw HMAC-SHA256 digest bytes for webhook signature verification.
hmacSha256 :: ByteString -> ByteString -> ByteString
hmacSha256 secret payload = BA.convert (HMAC.hmac secret payload :: HMAC.HMAC SHA256)


-- | Lowercase hex-encoded HMAC-SHA256 digest of @payload@ under UTF-8 @secret@.
--
-- >>> hmacSha256Hex "key" "The quick brown fox jumps over the lazy dog"
-- "f7bc83f430538424b13298e6aa6fb143ef4d59a14946175997479dbc2d1a3cd8"
hmacSha256Hex :: Text -> ByteString -> Text
hmacSha256Hex secret = decodeUtf8 . B16.encode . hmacSha256 (encodeUtf8 secret)


-- | A webhook's signed Unix-seconds timestamp is within five minutes of @now@, past or
-- future, so a captured request cannot be replayed later.
--
-- >>> import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
-- >>> let t0 = posixSecondsToUTCTime 1700000000
-- >>> map (freshWebhookTimestamp t0) ["1700000000", "1700000300", "1700000301", "1699999699", "", "abc"]
-- [True,True,False,False,False,False]
freshWebhookTimestamp :: UTCTime -> Text -> Bool
freshWebhookTimestamp now ts =
  not (T.null ts) && T.all isDigit ts && any (\seconds -> abs (utcTimeToPOSIXSeconds now - fromInteger seconds) <= 300) (readMaybe @Integer $ toString ts)


-- | Encode a value as JSON Text (data attributes, widget JSON, etc.)
encodeText :: AE.ToJSON a => a -> Text
encodeText = decodeUtf8 . AE.encode


-- | JSON safe to splice into an inline @<script>@ (or a @type=application/json@ one): aeson
-- leaves @<@ alone, so a telemetry service name or a widget title holding @</script>@ closed
-- the element and the rest parsed as HTML.
--
-- >>> scriptJson ("</script><img src=x onerror=alert(1)>" :: Text)
-- "\"\\u003c/script\\u003e\\u003cimg src=x onerror=alert(1)\\u003e\""
scriptJson :: AE.ToJSON a => a -> Text
scriptJson = T.replace "\x2029" "\\u2029" . T.replace "\x2028" "\\u2028" . T.replace "&" "\\u0026" . T.replace ">" "\\u003e" . T.replace "<" "\\u003c" . encodeText


-- | @FreeTierSampled oneIn limit@: today's events are being kept about one in @oneIn@.
data FreeTierStatus = NotFreeTier | FreeTierOk | FreeTierSampled Int Int | FreeTierExceeded Int Int
  deriving stock (Eq, Generic, Show)
  deriving anyclass (Default)


freeTierUsageBanner :: Text -> FreeTierStatus -> Html ()
freeTierUsageBanner billingHref = \case
  FreeTierSampled oneIn limit -> banner "bg-fillWarning-weak text-textWarning" ("Free tier: today\x2019s events are sampled, about 1 in " <> toHtml (fmtInt oneIn) <> " kept, to stay within " <> toHtml (fmtInt limit) <> " a day.") "Upgrade to keep every event \x2192"
  FreeTierExceeded{} -> banner "bg-fillError-weak text-textError" "Daily cap reached \x2014 new events are dropped until 00:00 UTC." "Upgrade to keep sending events \x2192"
  NotFreeTier; FreeTierOk -> pass
  where
    banner :: Text -> Html () -> Html () -> Html ()
    banner tone msg cta = div_ [class_ $ "flex w-full text-center items-center px-4 gap-4 py-1 rounded-lg justify-center " <> tone] do
      strong_ msg
      a_ [class_ "underline underline-offset-2 link font-medium", href_ billingHref] cta


-- | From today's (seen, kept) under a daily @limit@: sampled once about half or more is left out, and
-- exceeded at the hard ceiling, where nothing more is kept.
--
-- >>> map (freeTierUsageStatus 100) [(50, 50), (101, 100), (149, 100), (400, 100), (900, 120)]
-- [FreeTierOk,FreeTierOk,FreeTierOk,FreeTierSampled 4 100,FreeTierExceeded 120 100]
freeTierUsageStatus :: Int -> (Int, Int) -> FreeTierStatus
freeTierUsageStatus limit (seen, kept)
  | kept >= IngestBudget.hardCap limit = FreeTierExceeded kept limit
  | oneIn >= 2 = FreeTierSampled oneIn limit
  | otherwise = FreeTierOk
  where
    oneIn = round (fromIntegral seen / fromIntegral (max 1 kept) :: Double)


serviceColors :: V.Vector Text
serviceColors =
  -- Ordered for maximum hue separation: any 3 consecutive colors are visually distinct
  V.fromList $ words "bg-blue-400 bg-green-400 bg-amber-400 bg-purple-400 bg-teal-400 bg-orange-400 bg-sky-400 bg-lime-400 bg-indigo-400 bg-yellow-400 bg-pink-400 bg-emerald-400 bg-violet-400 bg-cyan-400 bg-fuchsia-400"


getServiceColors :: V.Vector Text -> HashMap Text Text
getServiceColors = HM.fromList . V.toList . V.map (toSnd serviceFillColor)


-- | Light-theme ECharts colors; matches colorMapping.ts LIGHT_THEME_COLORS.
themeColorsHex :: V.Vector Text
themeColorsHex =
  V.fromList $ words "#3b82f6 #ef4444 #16a34a #d97706 #a855f7 #0d9488 #ea580c #0284c7 #f43f5e #5f9c0b #6366f1 #bd7d00 #ec4899 #059669 #8b5cf6 #0891b2 #d946ef #64748b #5470c6 #e05d44"


nullishNames, percentileNames :: HS.HashSet Text
nullishNames = HS.fromList ["null", "undefined", "unknown"]
percentileNames = HS.fromList ["median", "max", "min", "q1", "q3"]


-- | Get hex color for chart series - auto-detects type (status code, percentile, or generic)
getSeriesColorHex :: Text -> Text
getSeriesColorHex name
  | T.null name = themeColorsHex V.! 0
  | T.toLower name == "unset" = "#7c8db5"
  | HS.member (T.toLower name) nullishNames = "#9ca3af"
  | isStatusCode name = statusCodeColorHex (fromMaybe 0 $ readMaybe $ toString name)
  | isPercentile name = percentileColorHex name
  | otherwise = themeColorsHex V.! hashTextToIndex name
  where
    isStatusCode t = T.length t == 3 && T.all isDigit t && T.head t `elem` ("2345" :: String)
    isPercentile t = T.isPrefixOf "p" (T.toLower t) || HS.member (T.toLower t) percentileNames
    hashTextToIndex t = fromIntegral (xxHash (encodeUtf8 t)) `mod` V.length themeColorsHex
    statusCodeColorHex code
      | code >= 200 && code < 300 = "#059669"
      | code >= 300 && code < 400 = "#0284c7"
      | code >= 400 && code < 500 = "#d97706"
      | code >= 500 = "#ef4444"
      | otherwise = "#a855f7"
    percentileColorHex p = case T.toLower p of
      v | v `elem` ["p50", "median", "min"] -> "#0d9488"
      v | v `elem` ["p75", "q1"] -> "#3b82f6"
      "p90" -> "#b38600"
      v | v `elem` ["p95", "q3"] -> "#ea580c"
      "p99" -> "#ef4444"
      v | v `elem` ["p100", "max"] -> "#f43f5e"
      _ -> themeColorsHex V.! hashTextToIndex p


toXXHash :: Text -> Text
toXXHash = T.justifyRight 8 '0' . T.take 8 . fromString . flip showHex "" . xxHash . encodeUtf8


-- | Succinct “dot‑notation → nested JSON”: lodash‑merge each singleton path into an empty object.
nestedJsonFromDotNotation :: [(Text, AE.Value)] -> AE.Value
nestedJsonFromDotNotation = mergeDotNotation (AE.object [])


-- | 'lodashMerge' each dotted path into a value, rebuilding only the objects on that path: merging
-- a singleton object per path rebuilt the whole accumulator for every attribute of every record.
--
-- >>> let viaMerge = foldl' (\acc (k, v) -> lodashMerge acc $ foldr (\p x -> AE.object [AEK.fromText p AE..= x]) v (T.splitOn "." k))
-- >>> let pairs = [("a.b", AE.Number 1), ("a", AE.object ["c" AE..= AE.Array [AE.Number 1, AE.Number 2]]), ("a.c", AE.Array [AE.Number 3]), ("a.b.d", AE.Null), ("e", "x"), ("e.f", AE.Bool True), ("a.b", AE.object ["g" AE..= True])] :: [(Text, AE.Value)]
-- >>> [mergeDotNotation base pairs == viaMerge base pairs | base <- [AE.object [], AE.Null, AE.object ["a" AE..= AE.object ["z" AE..= True], "e" AE..= True]]]
-- [True,True,True]
mergeDotNotation :: AE.Value -> [(Text, AE.Value)] -> AE.Value
mergeDotNotation = foldl' (\acc (k, v) -> go v (AEK.fromText <$> T.splitOn "." k) acc)
  where
    go v [] old = lodashMerge old v
    go v (k : ks) (AE.Object o) = AE.Object $ AEKM.insert k (maybe (nest v ks) (go v ks) (AEKM.lookup k o)) o
    go v ks _ = nest v ks
    nest = foldr (\k -> AE.Object . AEKM.singleton k)


isDemoAndNotSudo :: Projects.ProjectId -> Bool -> Bool
isDemoAndNotSudo pid isSudo = pid == Projects.demoProjectId && not isSudo


-- | Percent-encoded query string, prefixed with @?@ when non-empty.
--
-- >>> queryStringFrom [("key", Just "a b"), ("empty", Nothing)]
-- "?key=a%20b&empty"
-- >>> queryStringFrom []
-- ""
queryStringFrom :: [(Text, Maybe Text)] -> Text
queryStringFrom = decodeUtf8 . URI.renderQuery True . map (bimap encodeUtf8 (fmap encodeUtf8))


toUriStr :: Text -> Text
toUriStr s = decodeUtf8 $ urlEncode True (encodeUtf8 s)


-- | The canonical since-window vocabulary: key, width in seconds, and the label the
-- user sees. 'Pkg.Components.TimePicker.timePickerItems' is derived from this, so the
-- two cannot drift. They had: every one of these eleven labels differed in case or
-- plural from the picker's ("Last Hour" vs "Last hour", "Last 5 min" vs "Last 5 mins"),
-- and since the picker resolves a label by looking the key up in its own list, the same
-- control read differently depending on which parser the handler happened to use.
sinceWindows :: [(Text, (Integer, Text))]
sinceWindows =
  [ ("5M", (300, "Last 5 mins"))
  , ("15M", (900, "Last 15 mins"))
  , ("30M", (1800, "Last 30 mins"))
  , ("1H", (3600, "Last hour"))
  , ("3H", (3600 * 3, "Last 3 hours"))
  , ("6H", (3600 * 6, "Last 6 hours"))
  , ("12H", (3600 * 12, "Last 12 hours"))
  , ("24H", (3600 * 24, "Last 24 hours"))
  , ("3D", (3600 * 24 * 3, "Last 3 days"))
  , ("7D", (3600 * 24 * 7, "Last 7 days"))
  , ("14D", (3600 * 24 * 14, "Last 14 days"))
  , ("30D", (3600 * 24 * 30, "Last 30 days"))
  ]


-- A newtype wrapper that uses the FromJSON instance to implement FromHttpApiData,
-- without requiring quotes for string values in URLs.
newtype JSONHttpApiData a = JSONHttpApiData a


-- Container form fields arrive as one JSON array in a single value, so @FromForm@
-- derivation needs these. They are deliberately narrow: they replaced a
-- @{-# OVERLAPPABLE #-} AE.FromJSON a => FromHttpApiData a@ orphan in
-- 'Pkg.Components.Widget' that rerouted query-param parsing for *every*
-- JSON-decodable type through JSON decoding, in every module transitively
-- importing it. For a single JSON-encoded param, use 'JSONHttpApiData' instead of
-- widening these.
instance AE.FromJSON a => FromHttpApiData [a] where
  parseQueryParam = first toText . AE.eitherDecodeStrict . encodeUtf8


instance AE.FromJSON a => FromHttpApiData (V.Vector a) where
  parseQueryParam = first toText . AE.eitherDecodeStrict . encodeUtf8


instance FromHttpApiData AE.Value where
  parseQueryParam = first toText . AE.eitherDecodeStrict . encodeUtf8


instance AE.FromJSON a => FromHttpApiData (JSONHttpApiData a) where
  -- Parse as raw JSON; on failure retry quoted, so bare strings work unquoted in URLs.
  parseUrlPiece t = bimap fromString JSONHttpApiData $ AE.eitherDecodeStrict' (encodeUtf8 t) <> AE.eitherDecodeStrict' (encodeUtf8 $ "\"" <> t <> "\"")


instance AE.ToJSON a => ToHttpApiData (JSONHttpApiData a) where
  toUrlPiece (JSONHttpApiData a) =
    let t = encodeText a
     in fromMaybe t $ T.stripSuffix "\"" =<< T.stripPrefix "\"" t


-- | >>> showFFloat' 3 0.0158
-- "0.016"
-- >>> showFFloat' 0 79.6
-- "80"
showFFloat' :: Int -> Double -> Text
showFFloat' places x = toText $ showFFloat (Just places) x ""


-- | The one byte formatter. Binary units, matching how a kubelet limit is written
-- (@1Gi@, not @1GB@) and what the chart axis formatter renders client-side (see
-- @isBytes@ in "Pkg.Components.Widget").
--
-- 'Real' rather than a fixed width so the @Int@, @Int64@ and @Double@ call sites
-- share it; it replaced three formatters that disagreed on both the divisor and
-- the unit spelling.
--
-- >>> map formatBytes [0 :: Int, 1536, 1073741824]
-- ["0 B","1.5 KiB","1 GiB"]
formatBytes :: Real a => a -> Text
formatBytes = go "B" ["KiB", "MiB", "GiB", "TiB", "PiB"] . realToFrac
  where
    go _ (next : rest) v | abs v >= 1024 = go next rest (v / 1024)
    go unit _ v = trim v <> " " <> unit
    trim v = let r = showFFloat' 1 v in fromMaybe r (T.stripSuffix ".0" r)


-- | Pretty print count numbers, converting large values to K/M/B format.
-- A whole multiple prints without a trailing tenth.
--
-- >>> map prettyPrintCount [-1500, 999, 1000, 1500, 200000, 1534999, 2000000000]
-- ["-1.5K","999","1K","1.5K","200K","1.5M","2B"]
prettyPrintCount :: Int -> Text
prettyPrintCount n0
  | n >= 1_000_000_000 = scaled 1_000_000_000 "B"
  | n >= 1_000_000 = scaled 1_000_000 "M"
  | n >= 1_000 = scaled 1_000 "K"
  | otherwise = sign <> T.show n
  where
    sign = bool "" "-" (n0 < 0)
    n = abs (toInteger n0)
    -- Drop a .0 tenth rather than print it: "200.0K" is noise on a scanning surface.
    scaled unit suffix =
      let (whole, tenth) = (n `div` unit, (n `mod` unit) `div` (unit `div` 10))
       in sign <> T.show whole <> memptyIfFalse (tenth /= 0) ("." <> T.show tenth) <> suffix


-- | A model call's input and output tokens, as every LLM surface prints them.
--
-- >>> tokenFlow (Just 1200) (Just 340)
-- Just "1.2K \8594 340 tok"
tokenFlow :: Maybe Double -> Maybe Double -> Maybe Text
tokenFlow i o = (\a b -> prettyPrintCount (round a) <> " → " <> prettyPrintCount (round b) <> " tok") <$> i <*> o


-- | Map a raw backend (Postgres / TimeFusion) error message to a short, safe
-- user-facing label. Raw detail stays in logs/spans, never the UI. Covers both
-- Postgres phrasing and TimeFusion's DataFusion-wrapped forms since prod reads
-- can hit either backend.
--
-- >>> sanitizeBackendError "This feature is not implemented: Unsupported SQL type jsonpath"
-- "This query isn't supported on the current data source"
-- >>> sanitizeBackendError "FATAL:  the database system is starting up"
-- "Database temporarily unavailable \8212 retrying may help"
-- >>> sanitizeBackendError "Hasql: pool acquisition timeout"
-- "Database temporarily unavailable \8212 retrying may help"
-- >>> sanitizeBackendError "Not enough memory to continue external sort.\ncaused by\nResources exhausted: Additional allocation failed for ExternalSorter[0]"
-- "Database temporarily unavailable \8212 retrying may help"
-- >>> sanitizeBackendError "ERROR: column \"foo\" does not exist"
-- "Column not found"
-- >>> sanitizeBackendError "Schema error: No field named bar"
-- "Column not found"
-- >>> sanitizeBackendError "some entirely novel failure"
-- "Query execution failed"
sanitizeBackendError :: Text -> Text
sanitizeBackendError raw
  | colNotFound = "Column not found"
  | tableNotFound = "Table not found"
  | has "canceling statement due to" = "Query timed out"
  | dbUnavailable = "Database temporarily unavailable — retrying may help"
  | has "not implemented" = "This query isn't supported on the current data source"
  | otherwise = "Query execution failed"
  where
    msg = T.toLower raw
    has = (`T.isInfixOf` msg)
    colNotFound = (has "does not exist" && has "column") || any has ["no field named", "unknown column"]
    tableNotFound = (has "does not exist" && has "relation") || has "unknown table" || (has "table" && has "not found")
    -- TF's FairSpillPool divides its query pool by the number of *registered*
    -- spillable consumers, so a sort can be refused while the pool is nearly
    -- empty. It clears as soon as the fleet quiets down — a retry genuinely helps.
    dbUnavailable =
      any has ["pool acquisition timeout", "starting up", "resources exhausted", "not enough memory"]
        || (has "connection" && any has ["refused", "closed"])


insertCommas :: Text -> Text
insertCommas = T.reverse . T.intercalate "," . T.chunksOf 3 . T.reverse


-- | Format an integer with thousand separators.
--
-- >>> map fmtInt [0 :: Int, -42, 999, 1000, -1234567]
-- ["0","-42","999","1,000","-1,234,567"]
fmtInt :: Integral a => a -> Text
fmtInt n = bool "" "-" (n < 0) <> insertCommas (T.show (abs (toInteger n)))


-- | Format a Double with thousand separators, optionally to a fixed number of
-- decimal places. Handles negatives (including @-0.5@), small values without
-- scientific notation, @NaN@, and @Infinity@.
--
-- >>> map (formatFixedCommas Nothing) [0, -0.5, 1000, -1234.56, 1e-5, 0/0, 1/0]
-- ["0","-0.5","1,000","-1,234.56","0.00001","NaN","Infinity"]
-- >>> map (formatFixedCommas (Just 2)) [0, -0.001, 1250.5, -1234.567]
-- ["0.00","0.00","1,250.50","-1,234.57"]
formatFixedCommas :: Maybe Int -> Double -> Text
formatFixedCommas decimals d
  | isNaN d || isInfinite d = T.show d
  | otherwise =
      let raw = toText $ showFFloat decimals (abs d) ""
          (whole, frac) = T.breakOn "." raw
          sign = bool "" "-" (d < 0 && not (T.all (\c -> c == '0' || c == '.') raw))
       in sign <> insertCommas whole <> case decimals of
            Just _ -> frac
            Nothing -> case T.dropWhileEnd (== '0') frac of
              "." -> ""
              r -> r


-- | Format a Double with thousand separators, trimming trailing decimal zeros.
--
-- >>> map formatWithCommas [0, -0.5, 1000, 1000.55]
-- ["0","-0.5","1,000","1,000.55"]
formatWithCommas :: Double -> Text
formatWithCommas = formatFixedCommas Nothing


messageKeys :: [Text]
messageKeys =
  words
    """
    msg message @message @m short_message full_message raw_message original_message event text data body
    log.message log logmessage log_message Message MSG Msg m @msg @text @event content description detail details
    info information payload value record entry log.entry log.text log.event log.body log_entry log_text log_event
    log_body logMessage logMsg logText logEvent log.msg @log @content @data @body @payload @detail @details
    @description @info event_message eventMessage event.message event_msg eventMsg event.msg message_text
    messageText message.text msg_text msgText msg.text text_message textMessage text.message note notes comment
    comments statement line logline log_line log.line @line @logline output log_output log.output @output string
    str s txt message_body messageBody message.body msg_body msgBody msg.body _message _msg __message __msg
    """


extractMessageFromLog :: Value -> Maybe Text
extractMessageFromLog (AE.Object obj) =
  asum [render <$> AEKM.lookup (AEK.fromText key) obj | key <- messageKeys]
  where
    render = \case AE.String s -> s; v -> encodeText v
extractMessageFromLog _ = Nothing


-- | Tailwind fill class for a service, chosen by hashing its name. The single source of
-- the mapping: 'getServiceColors' is this function over a vector of names.
serviceFillColor :: Text -> Text
serviceFillColor name = serviceColors V.! (fromIntegral (xxHash (encodeUtf8 name)) `mod` V.length serviceColors)


-- | Get fill color from status code text (first char: "2xx", "3xx", etc.)
statusFillColorText :: Text -> Text
statusFillColorText val = case T.take 1 val of
  "5" -> "bg-fillError-strong"
  "4" -> "bg-fillWarning-strong"
  "3" -> "bg-fillBrand-strong"
  "2" -> "bg-fillSuccess-strong"
  _ -> "bg-fillStrong"


-- | Get fill color class for HTTP methods
methodFillColor :: Text -> Text
methodFillColor method = case T.toUpper method of
  "POST" -> "bg-fillSuccess-strong"
  "PUT" -> "bg-fillWarning-strong"
  "DELETE" -> "bg-fillError-strong"
  _ -> "bg-fillBrand-strong"


-- | Get fill color class for log levels
levelFillColor :: Text -> Text
levelFillColor level = case T.toLower level of
  v | "error" `T.isInfixOf` v || "fatal" `T.isInfixOf` v -> "bg-fillError-strong"
  v | "warn" `T.isInfixOf` v -> "bg-fillWarning-strong"
  v | "info" `T.isInfixOf` v -> "bg-fillBrand-strong"
  v | "debug" `T.isInfixOf` v || "trace" `T.isInfixOf` v -> "bg-fillStrong"
  _ -> "bg-fillWeak"


-- | Single-pass scanner that replaces variable tokens (IDs, numbers, dates, etc.) with type placeholders.
-- Used for log pattern grouping — normalizes log messages so structurally identical messages cluster together.
--
-- >>> map replaceAllFormats ["123", "c73bcdcc-2669-4bf6-81d3-e4ae73fb11fd", "550e8400-e29b-41d4-a716-446655440000", "507f1f77bcf86cd799439011"]
-- ["{integer}","{uuid}","{uuid}","{uuid}"]
--
-- >>> map replaceAllFormats ["e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855", "356a192b7913b04c54574d18c28d46e6395428ab", "5d41402abc4b2a76b9719d911017c592"]
-- ["{sha256}","{sha1}","{md5}"]
--
-- >>> replaceAllFormats "User 123 accessed endpoint c73bcdcc-2669-4bf6-81d3-e4ae73fb11fd"
-- "User {integer} accessed endpoint {uuid}"
--
-- >>> replaceAllFormats "Error at 192.168.0.1:8080 with status 404"
-- "Error at {ipv4}{port} with status {integer}"
--
-- >>> map replaceAllFormats ["Server on :8080", "localhost:3000", "api.com:443", ":22"]
-- ["Server on {port}","localhost{port}","api.com{port}","{port}"]
-- >>> replaceAllFormats "Connected to 10.0.0.1:443 and 192.168.1.100:22"
-- "Connected to {ipv4}{port} and {ipv4}{port}"
--
-- >>> replaceAllFormats "Responses: 200, 301, 404, 500"
-- "Responses: {integer}, {integer}, {integer}, {integer}"
--
-- >>> replaceAllFormats "GET /api/v2/users/123/orders/456 returned 200"
-- "GET /api/v{integer}/users/{integer}/orders/{integer} returned {integer}"
--
-- >>> replaceAllFormats "User 550e8400-e29b-41d4-a716-446655440000 connected from 192.168.1.50:9876"
-- "User {uuid} connected from {ipv4}{port}"
--
-- >>> replaceAllFormats "Hash: a94a8fe5ccb19ba61c4c0873d391e987982fbbd3, Status: 403, Port: :8443"
-- "Hash: {sha1}, Status: {integer}, Port: {port}"
--
-- >>> replaceAllFormats "Processing request 123456 at 2023-10-15:3000"
-- "Processing request {integer} at {YYYY-MM-DD}{port}"
--
-- >>> map replaceAllFormats ["Mixed: 192.168.1.1 123 :80 404", "0xDEADBEEF", "Values: 999, 1000, 1001"]
-- ["Mixed: {ipv4} {integer} {port} {integer}","{hex}","Values: {integer}, {integer}, {integer}"]
--
-- >>> map replaceAllFormats ["10.0.0.1", "172.16.0.1", "192.168.1.1", "255.255.255.0"]
-- ["{ipv4}","{ipv4}","{ipv4}","{ipv4}"]
--
-- >>> map replaceAllFormats ["Multiple formats: 123 abc def456789 :9000", "Log entry 404 at 10.0.0.1:8080"]
-- ["Multiple formats: {integer} abc def{integer} {port}","Log entry {integer} at {ipv4}{port}"]
--
-- >>> replaceAllFormats "eyJhbGciOiJSUzI1NiIsInR5cCI6IkpXVCJ9.eyJzdWIiOiIxMjM0NTY3ODkwIn0.signature sent to user@example.com"
-- "{jwt} sent to {email}"
--
-- >>> replaceAllFormats "2023-10-14 10:29:38 ERROR: Connection refused"
-- "{YYYY-MM-DD HH:MM:SS} ERROR: Connection refused"
--
-- >>> replaceAllFormats "[2023-10-14T10:29:38.123Z] INFO: Started"
-- "[{YYYY-MM-DDThh:mm:ss.sTZD}] INFO: Started"
--
-- >>> replaceAllFormats "123-45-6789 is a SSN"
-- "{ssn} is a SSN"
--
-- >>> replaceAllFormats "{\"status_code\":200,\"count\":42}"
-- "{\"status_code\":{integer},\"count\":{integer}}"
--
-- >>> replaceAllFormats "Oct 14, 2023 - User 12345 logged in"
-- "{Mon DD, YYYY} - User {integer} logged in"
--
-- >>> replaceAllFormats "Error on 14-Oct-2023 at 10:30"
-- "Error on {DD-Mon-YYYY} at {integer}{port}"
--
-- >>> replaceAllFormats "Jan 1, 2024 and Feb 28, 2025"
-- "{Mon DD, YYYY} and {Mon DD, YYYY}"
--
-- >>> replaceAllFormats "1-Jan-2024 then 31-Dec-2025"
-- "{DD-Mon-YYYY} then {DD-Mon-YYYY}"
--
-- >>> replaceAllFormats "Event on 5-Mar-2023 at noon"
-- "Event on {DD-Mon-YYYY} at noon"
--
-- >>> replaceAllFormats "notJan 1, 2024"
-- "notJan {integer}, {integer}"
--
-- >>> replaceAllFormats "14-Oct-2023 and Oct 14, 2023"
-- "{DD-Mon-YYYY} and {Mon DD, YYYY}"
--
-- >>> replaceAllFormats "Sep 3, 2024 then 7-Sep-2024 end"
-- "{Mon DD, YYYY} then {DD-Mon-YYYY} end"
--
-- A hex run of a length no named digest claims still normalises, rather than shattering
-- into a value-dependent mix of `{integer}` and leftover letters. Two order ids have to
-- reach the same string or they become two error groups:
--
-- >>> map replaceAllFormats ["SB-3FDBA2D0A0A2", "SB-90770E7BA9FD"]
-- ["SB-{hex}","SB-{hex}"]
--
-- Below the floor it stays an integer, so a short hex-looking token that genuinely tells
-- two errors apart is still allowed to:
--
-- >>> map replaceAllFormats ["code 1A2B3C", "code 4D5E6F"]
-- ["code {integer}A{integer}B{integer}C","code {integer}D{integer}E{integer}F"]
--
-- Failed JWT candidates remain text, including nested prefixes; later valid tokens still match.
-- >>> replaceAllFormats "eyJeyJeyJ! eyJabc..bad eyJgood.payload.signature user@example.com next@other.org"
-- "eyJeyJeyJ! eyJabc..bad {jwt} {email} {email}"
-- >>> map replaceAllFormats ["λcode1", "λcode2"] == ["λcode{integer}", "λcode{integer}"]
-- True
-- >>> replaceAllFormats (T.replicate 1000 "9") == replaceAllFormats (T.replicate 1001 "9")
-- True
-- >>> map replaceAllFormats ["", "::::::", "0x0x0x0x", "123.456.789.012", "Module failed at /app/src/main.js:42:15"]
-- ["","::::::","{hex}x{hex}x","{float}.{float}","Module failed at /app/src/main.js{port}{port}"]
-- >>> map replaceAllFormats ["postgres://user:pass@localhost:5432/mydb", "redis://192.168.1.10:6379/0", "pod-abc123def-xyz789", "i-0a1b2c3d4e5f67890", "CPU usage: 85.5%"]
-- ["postgres://user:pass@localhost{port}/mydb","redis://{ipv4}{port}/{integer}","pod-abc{integer}def-xyz{integer}","i-{hex}","CPU usage: {float}%"]
replaceAllFormats :: Text -> Text
replaceAllFormats !input = toText . TLB.toLazyText $ go Nothing (replacePrePass input)
  where
    -- Pre-pass: replace emails, JWTs, and text dates before the main scan
    replacePrePass :: Text -> Text
    replacePrePass = replaceJWTs . replaceEmails . replaceTextDates

    -- Replace text-based date formats: "Oct 14, 2023" and "14-Oct-2023" in a single pass.
    -- Uses a deferred "DD-" buffer so DD-Mon-YYYY can be detected without backtracking.
    monthSet :: HS.HashSet Text
    monthSet = HS.fromList ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"]

    replaceTextDates :: Text -> Text
    replaceTextDates !txt = toText . TLB.toLazyText $ scanMons Nothing Nothing txt

    flushDef :: Maybe (TLB.Builder, Text) -> TLB.Builder
    flushDef = foldMap \(pb, dd) -> pb <> TLB.fromText dd

    -- prev: last emitted char (for boundary checks)
    -- deferred: a "DD-" prefix held back in case the next token is a month (Nothing or Just (prefixBeforeDD, ddDash))
    scanMons :: Maybe Char -> Maybe (TLB.Builder, Text) -> Text -> TLB.Builder
    scanMons !prev !deferred !t
      -- End of input: flush deferred and remaining text
      | T.null t = flushDef deferred
      | T.compareLength t 3 == LT = flushDef deferred <> TLB.fromText t
      -- Check for month abbreviation
      | let mon = T.take 3 t
      , HS.member mon monthSet
      , maybe True (not . isAlpha) prev
      , monthBoundaryAfter (T.drop 3 t) =
          let afterMon = T.drop 3 t
           in case matchMonDY afterMon of
                Just rest -> flushDef deferred <> TLB.fromText "{Mon DD, YYYY}" <> scanMons (Just '}') Nothing rest
                Nothing -> case deferred of
                  Just (prefBefore, _ddDash)
                    | Just rest <- matchDMonYFwd afterMon ->
                        prefBefore <> TLB.fromText "{DD-Mon-YYYY}" <> scanMons (Just '}') Nothing rest
                  _ ->
                    flushDef deferred
                      <> TLB.singleton (T.head t)
                      <> scanMons (Just (T.head t)) Nothing (T.drop 1 t)
      -- Detect "D-" or "DD-" that might precede a month: defer it
      | isNothing deferred
      , isDigit (T.head t)
      , let ds = T.takeWhile isDigit $ T.take 3 t
      , T.length ds <= 2
      , let r = T.drop (T.length ds) t
      , not (T.null r)
      , T.head r == '-'
      , let afterDash = T.drop 1 r
      , T.compareLength afterDash 3 /= LT
      , HS.member (T.take 3 afterDash) monthSet
      , maybe True (not . isAlphaNum) prev =
          scanMons (Just '-') (Just (mempty, ds <> "-")) afterDash
      -- Default: emit current char
      | otherwise =
          flushDef deferred
            <> TLB.singleton (T.head t)
            <> scanMons (Just (T.head t)) Nothing (T.drop 1 t)

    -- Check "-YYYY" after month name for DD-Mon-YYYY pattern
    matchDMonYFwd :: Text -> Maybe Text
    matchDMonYFwd afterMon = do
      rest <- (T.stripPrefix "-" >=> digitsN 4) afterMon
      rest <$ guard (T.null rest || not (isAlphaNum (T.head rest)))

    monthBoundaryAfter t = T.null t || not (isAlpha (T.head t))

    -- Match " DD[,] YYYY" after a month name
    matchMonDY :: Text -> Maybe Text
    matchMonDY !rest = do
      r1 <- T.stripPrefix " " rest
      let (day, r2) = T.span isDigit r1
      guard $ T.length day >= 1 && T.length day <= 2
      r5 <- (T.stripPrefix " " >=> digitsN 4) (fromMaybe r2 (T.stripPrefix "," r2))
      r5 <$ guard (T.null r5 || not (isAlphaNum (T.head r5)))

    replaceEmails :: Text -> Text
    replaceEmails = toText . TLB.toLazyText . emails
      where
        emails !txt =
          let (before, after) = T.breakOn "@" txt
              afterAt = T.drop 1 after
              (localRev, prefixRev) = T.span isLocalChar (T.reverse before)
              keepAt = TLB.fromText before <> "@" <> emails afterAt
           in if T.null after
                then TLB.fromText txt
                else maybe keepAt (\rest -> TLB.fromText (T.reverse prefixRev) <> "{email}" <> emails rest) (guard (not $ T.null localRev) >> tryEmailDomain afterAt)

    isLocalChar :: Char -> Bool
    isLocalChar c = isAlphaNum c || c `elem` ("._%+-" :: [Char])

    tryEmailDomain :: Text -> Maybe Text
    tryEmailDomain !afterAt = do
      let (domain, rest) = T.span (\c -> isAlphaNum c || c == '.' || c == '-') afterAt
          parts = T.splitOn "." domain
      guard $ length parts >= 2
      tld <- viaNonEmpty last parts
      guard $ T.length tld >= 2 && T.all isAlpha tld
      pure rest

    replaceJWTs :: Text -> Text
    replaceJWTs = toText . TLB.toLazyText . jwts
      where
        jwts !txt =
          let (before, after) = T.breakOn "eyJ" txt
              rest3 = T.drop 3 after
              -- A failed candidate cannot hide a valid JWT inside this same
              -- header run: every suffix would encounter the same separators.
              -- Advance past it once instead of rescanning each nested "eyJ".
              (header, rest) = T.span isBase64Url rest3
              keepHeader = "eyJ" <> TLB.fromText header <> jwts rest
           in if T.null after
                then TLB.fromText txt
                else TLB.fromText before <> maybe keepHeader (\r3 -> "{jwt}" <> jwts r3) (jwtTail rest3)

    -- Two more non-empty base64url segments, each dot-separated, after the "eyJ" header.
    jwtTail :: Text -> Maybe Text
    jwtTail !rest3 = do
      r1 <- T.stripPrefix "." $ T.dropWhile isBase64Url rest3
      let (seg2, r2) = T.span isBase64Url r1
      guard $ not (T.null seg2)
      r2' <- T.stripPrefix "." r2
      let (seg3, r3) = T.span isBase64Url r2'
      guard $ not (T.null seg3)
      pure r3

    isBase64Url :: Char -> Bool
    isBase64Url c = isAlphaNum c || c == '_' || c == '-'

    -- Main single-pass scanner. Triggers on digits and ':'
    go :: Maybe Char -> Text -> TLB.Builder
    go !prev !txt = case T.break trigger txt of
      (safe, rest)
        | T.null rest -> TLB.fromText safe
        | otherwise ->
            let lastCh = if T.null safe then prev else Just (T.last safe)
                ch = T.head rest
             in if ch == ':'
                  then TLB.fromText safe <> dispatchColon lastCh (T.drop 1 rest)
                  else -- Digit trigger: check for hex-alpha suffix to peel
                    case peelHexSuffix safe of
                      (safePre, hexPart)
                        | not (T.null hexPart) -> TLB.fromText safePre <> scanHexDigit (T.drop (T.length safePre) txt)
                      _ -> TLB.fromText safe <> scanDigit rest

    trigger :: Char -> Bool
    trigger c = isDigit c || c == ':'

    -- Peel trailing hex-alpha chars (a-f, A-F) from safe text
    peelHexSuffix :: Text -> (Text, Text)
    peelHexSuffix !t =
      let rev = T.reverse t
          (hexRev, preRev) = T.span isHexAlpha rev
       in (T.reverse preRev, T.reverse hexRev)

    -- Colon dispatch: context-aware port detection
    dispatchColon :: Maybe Char -> Text -> TLB.Builder
    dispatchColon !lastCh !rest
      | not (T.null rest) && isDigit (T.head rest) && isPortContext lastCh =
          let (digits, after) = T.span isDigit rest
           in if T.length digits <= 5
                then "{port}" <> go (Just '}') after
                else TLB.singleton ':' <> go (Just ':') rest
      | otherwise = TLB.singleton ':' <> go (Just ':') rest

    isPortContext :: Maybe Char -> Bool
    isPortContext Nothing = True -- start of line or after placeholder
    isPortContext (Just c) = isAlphaNum c || c `elem` ("})]-. " :: [Char])

    -- Fixed-length hex runs recognised as digests, shared by both hex scanners.
    -- Named digests first, then ANY long hex run.
    --
    -- The generic arm is what stops a hex-ish token of an unrecognised length from
    -- shattering: without it `classifyHexContinuation` falls back to `{integer}` for the
    -- leading digits and rescans the letters, so `SB-3FDBA2D0A0A2` and `SB-90770E7BA9FD`
    -- normalise to *different* strings and every order id becomes its own error group.
    -- Measured on 30 days of prod error_patterns: 1486 distinct hashes -> 783.
    --
    -- 12, not 8: at 8 this starts eating short commit SHAs and hex-looking words that are
    -- the only thing telling two errors apart, and the corpus says the extra reach is worth
    -- 13 groups (770 vs 783). 16 is far too loose a floor to be useful — it leaves the
    -- 12-15 char ids that dominate the fan-out (1134).
    hexDigest :: Int -> Bool -> Maybe TLB.Builder
    hexDigest len atBoundary
      | not atBoundary = Nothing
      | Just named <- lookup len [(64, "{sha256}"), (40, "{sha1}"), (32, "{md5}"), (24, "{uuid}")] = Just named
      | len >= 12 = Just "{hex}"
      | otherwise = Nothing

    -- Hex+digit sequence starting with hex alpha (from suffix peeling)
    scanHexDigit :: Text -> TLB.Builder
    scanHexDigit !txt =
      let (fullHex, rest) = T.span isHexDigit txt
          len = T.length fullHex
          atBoundary = T.null rest || not (isHexDigit (T.head rest))
          -- Fallback: emit one char at a time so digits within get replaced
          fallback = maybe (TLB.singleton (T.head txt) <> go (Just (T.head txt)) (T.drop 1 txt)) (<> go (Just '}') rest) (hexDigest len atBoundary)
       in if len >= 8 && not (T.null rest) && T.head rest == '-'
            then maybe fallback (\r -> "{uuid}" <> go (Just '}') r) (tryUUID txt)
            else fallback

    -- Starts with digit
    scanDigit :: Text -> TLB.Builder
    scanDigit !txt
      -- 0x hex literal
      | T.compareLength txt 2 /= LT && T.head txt == '0' && T.index txt 1 == 'x' =
          let (hexRun, rest) = T.span isHexDigit (T.drop 2 txt)
           in if T.null hexRun then "{integer}" <> go (Just '}') (T.drop 1 txt) else "{hex}" <> go (Just '}') rest
      | otherwise =
          let (digits, afterDigits) = T.span isDigit txt
              dLen = T.length digits
              nextIs c = not (T.null afterDigits) && T.head afterDigits == c
              uuidOrSSN = maybe (trySSNOrFallback digits afterDigits txt) (\rest -> "{uuid}" <> go (Just '}') rest) (tryUUID txt)
           in if
                -- Timestamp: 4 digits + '-' → try YYYY-MM-DD...
                | dLen == 4 && nextIs '-' -> maybe uuidOrSSN (\(placeholder, rest) -> placeholder <> go (Just '}') rest) (tryTimestamp afterDigits)
                -- Time: 1-2 digits + ':' → try HH:MM:SS
                | dLen >= 1 && dLen <= 2 && nextIs ':' ->
                    maybe ("{integer}" <> go (Just '}') afterDigits) (\(placeholder, rest) -> placeholder <> go (Just '}') rest) (tryTimeOnly digits (T.drop 1 afterDigits))
                -- UUID check: up to 8 hex digits + '-'
                | dLen <= 8 && nextIs '-' -> uuidOrSSN
                | otherwise -> classifyDigit txt digits afterDigits

    trySSNOrFallback :: Text -> Text -> Text -> TLB.Builder
    trySSNOrFallback !digits !afterDigits !txt
      -- SSN: 3 digits + '-' → NNN-NN-NNNN
      | T.length digits == 3 && not (T.null afterDigits) && T.head afterDigits == '-' =
          maybe (classifyDigit txt digits afterDigits) (\rest -> "{ssn}" <> go (Just '}') rest) (trySSN (T.drop 1 afterDigits))
      | otherwise = classifyDigit txt digits afterDigits

    classifyDigit :: Text -> Text -> Text -> TLB.Builder
    classifyDigit !txt !digits !afterDigits
      | T.null afterDigits = "{integer}" <> go (Just '}') afterDigits
      | T.head afterDigits == '.' = case tryIPv4 digits afterDigits of
          Just rest -> "{ipv4}" <> go (Just '}') rest
          Nothing ->
            let (decimals, rest) = T.span isDigit (T.drop 1 afterDigits)
             in if not (T.null decimals)
                  then "{float}" <> go (Just '}') rest
                  else "{integer}" <> TLB.singleton '.' <> go (Just '.') (T.drop 1 afterDigits)
      | isHexAlpha (T.head afterDigits) = classifyHexContinuation txt afterDigits
      | otherwise = "{integer}" <> go (Just '}') afterDigits

    classifyHexContinuation :: Text -> Text -> TLB.Builder
    classifyHexContinuation !txt !afterDigits =
      let (fullHex, rest) = T.span isHexDigit txt
          len = T.length fullHex
          atBoundary = T.null rest || not (isHexDigit (T.head rest))
          fallback
            | len == 8 && not (T.null rest) && T.head rest == '-' = maybe integerFb (\r -> "{uuid}" <> go (Just '}') r) (tryUUID txt)
            | otherwise = integerFb
          integerFb = "{integer}" <> go (Just '}') afterDigits
       in maybe fallback (<> go (Just '}') rest) (hexDigest len atBoundary)

    -- Timestamp: YYYY-MM-DD, optionally followed by ' HH:MM:SS' or 'THH:MM:SS[.sss][Z/+TZ]'
    tryTimestamp :: Text -> Maybe (TLB.Builder, Text)
    tryTimestamp !afterYear = do
      -- The 4-digit year is already consumed; afterYear starts with '-'
      r4 <- (T.stripPrefix "-" >=> digitsN 2 >=> T.stripPrefix "-" >=> digitsN 2) afterYear
      -- Got YYYY-MM-DD. Check for a time part: ' HH:MM:SS' or ISO 'THH:MM:SS[.sss][Z/±TZ]'
      pure $ fromMaybe ("{YYYY-MM-DD}", r4) do
        (sep, r5) <- T.uncons r4
        (placeholder, afterTime) <- case sep of
          ' ' -> Just ("{YYYY-MM-DD HH:MM:SS}", id)
          'T' -> Just ("{YYYY-MM-DDThh:mm:ss.sTZD}", skipTZD)
          _ -> Nothing
        (placeholder,) . afterTime <$> tryTimePart r5

    -- Parse HH:MM:SS[.sss] — returns the remaining text
    tryTimePart :: Text -> Maybe Text
    tryTimePart !txt = do
      r5 <- (digitsN 2 >=> T.stripPrefix ":" >=> digitsN 2 >=> T.stripPrefix ":" >=> digitsN 2) txt
      -- Optional fractional seconds
      pure $ case T.uncons r5 of
        Just ('.', r6) -> T.dropWhile isDigit r6
        _ -> r5

    -- Skip timezone suffix: Z, +HH:MM, -HH:MM, +HHMM, -HHMM
    skipTZD :: Text -> Text
    skipTZD !txt = case T.uncons txt of
      Just ('Z', rest) -> rest
      Just (c, rest)
        | c == '+' || c == '-' ->
            let (d1, r1) = T.span isDigit rest
             in if T.length d1 >= 2
                  then case T.uncons r1 of
                    Just (':', r2) -> let (d2, r3) = T.span isDigit r2 in if T.length d2 == 2 then r3 else r1
                    _ -> r1
                  else txt
      _ -> txt

    -- Standalone time: HH:MM:SS[.mmm] — digits already consumed, rest starts after ':'
    tryTimeOnly :: Text -> Text -> Maybe (TLB.Builder, Text)
    tryTimeOnly !hh !afterColon = do
      r3 <- (digitsN 2 >=> T.stripPrefix ":" >=> digitsN 2) afterColon
      let (placeholder, rest) = case T.uncons r3 of
            Just ('.', r4) ->
              let (frac, r5) = T.span isDigit r4
               in if not (T.null frac) then ("{HH:MM:SS.mmm}", r5) else ("{HH:MM:SS}", r3)
            _ -> ("{HH:MM:SS}", r3)
      Just (placeholder, rest)

    -- SSN: NN-NNNN (already consumed NNN and '-', rest starts after '-')
    trySSN :: Text -> Maybe Text
    trySSN = digitsN 2 >=> T.stripPrefix "-" >=> digitsN 4

    -- UUID: exactly 8-4-4-4-12 hex chars with dashes
    tryUUID :: Text -> Maybe Text
    tryUUID !txt = do
      r5 <- (hexSeg 8 >=> dashHex 4 >=> dashHex 4 >=> dashHex 4 >=> dashHex 12) txt
      r5 <$ guard (T.null r5 || not (isHexDigit (T.head r5)))
      where
        dashHex n = T.stripPrefix "-" >=> hexSeg n

    -- Exactly @n@ hex chars, returning what follows.
    hexSeg :: Int -> Text -> Maybe Text
    hexSeg n t = let (seg, rest) = T.splitAt n t in rest <$ guard (T.length seg == n && T.all isHexDigit seg)

    -- Exactly @n@ digits, returning what follows.
    digitsN :: Int -> Text -> Maybe Text
    digitsN n t = let (ds, rest) = T.span isDigit t in rest <$ guard (T.length ds == n)

    -- IPv4: N.N.N.N where N is 0-255
    tryIPv4 :: Text -> Text -> Maybe Text
    tryIPv4 !firstOctet !afterFirst = guard (isOctet firstOctet) *> (octet >=> octet >=> octet) afterFirst
      where
        octet t = T.stripPrefix "." t >>= \r -> let (o, rest) = T.span isDigit r in rest <$ guard (isOctet o)

    isOctet :: Text -> Bool
    isOctet t = let len = T.length t in len >= 1 && len <= 3 && T.all isDigit t && T.foldl' (\acc c -> acc * 10 + (fromEnum c - 48)) 0 t <= (255 :: Int)

    isHexAlpha :: Char -> Bool
    isHexAlpha c = (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')


truncateHour :: UTCTime -> UTCTime
truncateHour (UTCTime day dt) = UTCTime day (secondsToDiffTime $ floor dt `div` 3600 * 3600)


-- | Forward-progress offset between two epoch-ms timestamps: @"+0s"@, @"+5s"@, @"+1m 23s"@, @"+2h 5m"@.
-- For timeline rails where the leading @+@ marks "elapsed since the base event", not "ago".
formatOffset :: Integer -> Integer -> Text
formatOffset base ts
  | s < 60 = "+" <> T.show s <> "s"
  | s < 3600 = "+" <> T.show (s `div` 60) <> "m " <> T.show (s `mod` 60) <> "s"
  | otherwise = "+" <> T.show (s `div` 3600) <> "h " <> T.show ((s `mod` 3600) `div` 60) <> "m"
  where
    s = max 0 $ (ts - base) `div` 1000


-- | Checkbox carrying transient CSS/UI state (drawer, modal, disclosure, peer toggle),
-- never a submitted form field. Always emits @autocomplete="off"@ so browser
-- back/forward form-state restoration cannot shift another checkbox's state onto it
-- when async fragments (e.g. @#ai-dock-open@) change the document's checkbox count.
--
-- >>> let h = toStrict $ renderText $ uiToggle_ [id_ "d", class_ "hidden"]
-- >>> ("type=\"checkbox\"" `T.isInfixOf` h, "autocomplete=\"off\"" `T.isInfixOf` h)
-- (True,True)
uiToggle_ :: [Attribute] -> Html ()
uiToggle_ attrs = input_ (type_ "checkbox" : autocomplete_ "off" : attrs)


-- Reusable htmx attrs for tab-style nav links (preload + morph swap)
navTabAttrs :: [Attribute]
navTabAttrs =
  [ hxBoost_ "true"
  , hxTarget_ "#main-content"
  , hxSelect_ "#main-content"
  , term "hx-select-oob" "#main-sidenav:outerMorph,#main-navbar:outerMorph"
  , -- #main-content outlives the page in it, so a new page would open at the last one's offset.
    hxSwap_ "outerMorph scroll:top"
  , -- Rewritten just before navigation so the destination inherits the current time and
    -- telemetry scope from the URL, including scope changes made after this link rendered.
    data_ "preserve-page-context" ""
  , [__|on click set my.preloadState to 'DONE'|]
  ]


data DashboardSwap = TabPanel | WholePage


-- | The range comes from the live picker, not @url@: a range picked client-side leaves every
-- server-rendered link's @since@/@from@/@to@ stale, and a duplicate key resolves to the first.
-- A tab URL answers htmx with just the tab panel; a tabless dashboard's URL with the whole page.
dashboardContentNavAttrs :: DashboardSwap -> Text -> [Attribute]
dashboardContentNavAttrs target url =
  [ hxGet_ $ path <> foldMap (("?" <>) . T.intercalate "&" . toList) (nonEmpty kept)
  , hxVals_ "js:{...window.getTimeRange?.()}"
  , hxSwap_ "outerMorph"
  , hxPushUrl_ "true"
  , data_ "preserve-page-context" ""
  , [__|on click set my.preloadState to 'DONE'|]
  ]
    <> dashboardSwapTarget target
  where
    (path, qs) = T.breakOn "?" url
    kept = filter (not . (`elem` ["", "since", "from", "to"]) . T.takeWhile (/= '=')) $ T.splitOn "&" $ T.drop 1 qs


dashboardSwapTarget :: DashboardSwap -> [Attribute]
dashboardSwapTarget = \case
  TabPanel -> [hxTarget_ "#dashboard-tabs-content"]
  WholePage -> [hxTarget_ "#main-content", hxSelect_ "#main-content", term "hx-select-oob" "#main-sidenav:outerMorph,#main-navbar:outerMorph"]


-- | Section navigation is a @nav@ whose current link carries @aria-current@; view tabs
-- switch the same page's data and are an ARIA tablist.
data TabStrip = NavLinks | ViewTabs


-- | The one link-based tab strip: each tab is (label, href, active) and navigates with
-- 'navTabAttrs'. @extra@ adds nav classes such as a size modifier.
navTabStrip_ :: Monad m => TabStrip -> Text -> Text -> [(HtmlT m (), Text, Bool)] -> HtmlT m ()
navTabStrip_ kind label extra tabs = container [class_ $ "tabs tabs-box tabs-outline flex-nowrap items-center " <> extra, Aria.label_ label, term "hx-preload" "mouseover delay:80ms"] $ forM_ tabs \(name, href, active) ->
  a_ ([href_ href, class_ $ "tab h-auto! whitespace-nowrap" <> bool "" " tab-active font-semibold text-textStrong" active] <> mark active <> navTabAttrs) name
  where
    (container, mark) = case kind of
      NavLinks -> (nav_, \current -> [term "aria-current" "page" | current])
      ViewTabs -> (div_ . (role_ "tablist" :), \current -> [role_ "tab", Aria.selected_ $ bool "false" "true" current])


-- CSS anchor-positioned popover attrs (DaisyUI popover-target pattern), replacing focus-based `.dropdown`.
-- popoverTrigger_ goes on the trigger <button>; popoverPanel_ on the panel — both share the same id.
-- Neither carries a class_; the caller composes these with its own class_ (which must include the
-- DaisyUI `dropdown` base class that supplies position-area anchoring).
popoverTrigger_ :: Text -> [Attribute]
popoverTrigger_ pid = [term "popovertarget" pid, style_ $ "anchor-name:--anchor-" <> pid]


popoverPanel_ :: Text -> [Attribute]
popoverPanel_ pid = [id_ pid, term "popover" "auto", style_ $ "position-try:flip-block; position-anchor:--anchor-" <> pid]


-- | Panel attrs for the shared field context menu. Adds a bubbling click handler that
-- closes the popover after an item runs, and `halt`s so the click can't bubble to an
-- enclosing @<label for>@ (e.g. the facet-section collapse header) and toggle it.
fieldMenuPanel_ :: Text -> [Attribute]
fieldMenuPanel_ pid = popoverPanel_ pid <> [[__|on click call me.hidePopover() then halt|]]


-- | Makes a whole table row open the drawer: clickable, focusable, and Enter/Space activated.
drawerRowAttrs_ :: Text -> [Attribute]
drawerRowAttrs_ url =
  [ role_ "button"
  , tabindex_ "0"
  , style_ "cursor:pointer"
  , onkeydown_ "if(event.target===this&&(event.key==='Enter'||event.key===' ')){event.preventDefault();this.click()}"
  ]
    <> drawerLoadAttrs_ url


-- | HTMX attrs that open the global data drawer and load @url@ into it.
drawerLoadAttrs_ :: Text -> [Attribute]
drawerLoadAttrs_ url =
  [ hxGet_ url
  , hxTarget_ "#global-data-drawer-content"
  , hxSwap_ "innerHTML"
  , hxIndicator_ "#global-data-drawer-indicator"
  , term "hx-on::before:request" "const drawer = document.querySelector('#global-data-drawer'); drawer._returnFocus = event.currentTarget; if (!drawer.checked) { drawer.checked = true; drawer.dispatchEvent(new Event('change', { bubbles: true })); }"
  ]


renderMarkdown :: Text -> Html ()
renderMarkdown = fst . renderMarkdownToc


-- | Rendered markdown plus its @##@ headings as (anchor id, text); MMark already gives each heading that id.
-- MMark rejects input CommonMark accepts (agent reports with images, tables and raw tags), so those
-- fall back to GFM instead of printing the raw source; embedded HTML stays text.
--
-- >>> let html = toStrict $ renderText $ renderMarkdown "### Merge risk\n\nA <b>tag</b> ![Before](https://x.test/a.gif?sig=1) <sub>base</sub>\n\n| Check | Verdict |\n| :-- | :-- |\n| **Impact** | small |\n"
-- >>> map (`T.isInfixOf` html) ["<h3", "<table", "<strong>Impact", "&lt;b&gt;", "| :--"]
-- [True,True,True,True,False]
--
-- The fallback keeps the same URL policy: an external image there loaded on sight.
--
-- >>> let gfm = toStrict $ renderText $ renderMarkdown "| a |\n| - |\n| b |\n\n![x](https://example.invalid/p.gif?d=1) ![y](//example.invalid/q.gif) ![z](/rel.png) [ok](https://docs.example) [bad](javascript:alert(1)) [m](mailto:a@b.c)"
-- >>> map (`T.isInfixOf` gfm) ["<table", "example.invalid", "src=\"/rel.png\"", "href=\"https://docs.example\"", "javascript:", "href=\"mailto:a@b.c\""]
-- [True,False,True,True,False,True]
renderMarkdownToc :: Text -> (Html (), [(Text, Text)])
renderMarkdownToc = renderMarkdownTocWithPrefix ""


renderMarkdownTocWithPrefix :: Text -> Text -> (Html (), [(Text, Text)])
renderMarkdownTocWithPrefix prefix md = case MMark.parse "" md of
  Left _ -> (either (const $ toHtml md) (toHtmlRaw . sanitizeMarkdownHtml . toStrict . Markdown.renderHtml @()) $ runIdentity $ Markdown.commonmarkWith (textOnlyHtml $ gfmExtensions <> Markdown.defaultSyntaxSpec) "" md, [])
  Right parsed ->
    let doc = MMark.useExtension safeUrls $ if T.null prefix then parsed else MMark.useExtension scoped parsed
     in ( toHtmlRaw $ MMark.render doc
        , reverse $ MMark.runScanner doc $ MExt.scanner [] \acc -> \case
            MExt.Heading2 inlines -> (prefix <> MExt.headerId inlines, MExt.asPlainText inlines) : acc
            _ -> acc
        )
  where
    scoped =
      MExt.blockRender
        ( \render -> \case
            MExt.Heading1 content -> heading h1_ content
            MExt.Heading2 content -> heading h2_ content
            MExt.Heading3 content -> heading h3_ content
            MExt.Heading4 content -> heading h4_ content
            MExt.Heading5 content -> heading h5_ content
            MExt.Heading6 content -> heading h6_ content
            block -> render block
        )
        <> MExt.inlineRender
          ( \render -> \case
              MExt.Link label URI.URI{URI.uriScheme = Nothing, URI.uriAuthority = Left False, URI.uriPath = Nothing, URI.uriQuery = [], URI.uriFragment = Just fragment} title ->
                a_ ([href_ $ "#" <> prefix <> URI.unRText fragment] <> foldMap (pure . title_) title) $ foldMap render label
              inline -> render inline
          )
    heading element (inlines, body) = element [id_ $ prefix <> MExt.headerId (MExt.getOis inlines), tabindex_ "-1"] body >> toHtmlRaw ("\n" :: Text)
    -- Model output is rendered here, and telemetry steers the model: a @javascript:@ link ran
    -- on click, and any external image loaded on sight with whatever the model put in its URL.
    -- Links keep only http(s)/mailto/relative targets; images keep only relative ones.
    safeUrls = MExt.inlineRender \render -> \case
      MExt.Link label uri _ | not (linkSchemeOk uri) -> foldMap render label
      MExt.Image label uri _ | isJust (URI.uriScheme uri) || isRight (URI.uriAuthority uri) -> toHtml (MExt.asPlainText label)
      inline -> render inline


linkSchemeOk :: URI.URI -> Bool
linkSchemeOk uri = maybe True ((`elem` ["http", "https", "mailto"]) . T.toLower . URI.unRText) (URI.uriScheme uri)


-- | 'safeUrls' on commonmark HTML (the GFM fallback and project wiki pages): xss-sanitize, plus
-- images only from this origin and links only to http, https, mailto or relative targets.
--
-- >>> sanitizeMarkdownHtml "<img src=\"https://x.test/a.gif\"><img src=\"/a.png\"><a href=\"javascript:x\">j</a>"
-- "<img><img src=\"/a.png\"><a>j</a>"
sanitizeMarkdownHtml :: Text -> Text
sanitizeMarkdownHtml = filterTags (balanceTags . safeTagsCustom safeTagName urls . clearTags)
  where
    urls attr@(name, value) =
      sanitizeAttribute attr >>= \kept -> case name of
        "src" -> kept <$ guard (any (\uri -> isNothing (URI.uriScheme uri) && isLeft (URI.uriAuthority uri)) (URI.mkURI @Maybe value))
        "href" -> kept <$ guard (any linkSchemeOk (URI.mkURI @Maybe value))
        _ -> Just kept


-- | Embedded HTML is text; only Markdown constructs may create markup.
textOnlyHtml :: forall a. Markdown.IsBlock (Markdown.Html a) (Markdown.Html a) => Markdown.SyntaxSpec Identity (Markdown.Html a) (Markdown.Html a) -> Markdown.SyntaxSpec Identity (Markdown.Html a) (Markdown.Html a)
textOnlyHtml syntax =
  syntax
    { Markdown.syntaxBlockSpecs = filter ((/= (MarkdownBlocks.rawHtmlSpec @Identity @(Markdown.Html a) @(Markdown.Html a)).blockType) . (.blockType)) syntax.syntaxBlockSpecs
    , Markdown.syntaxInlineParsers = (Markdown.str . Markdown.untokenize <$> Parsec.try ((:) <$> symbol '<' <*> MarkdownTag.htmlTag)) : syntax.syntaxInlineParsers
    }


jsonToMap :: AE.Value -> Maybe (Map Text AE.Value)
jsonToMap = \case AE.Object o -> Just $ AEKM.toMapText o; _ -> Nothing


-- | Resolve a summary `style` token to a pill class. Mirrors the log-list TS
-- renderer (`getStyleClass` + STYLE_MAPPINGS in log-list-utils.ts) so detail-view
-- pills carry the same method/status/db colors as the list rows. `badge-*` tokens
-- (badge-GET, badge-2xx, badge-mysql, …) pass through verbatim on a `cbadge-sm`
-- base; `right-` alignment prefixes are dropped (detail header wraps).
summaryStyleClass :: Text -> Text
summaryStyleClass style
  | "text-" `T.isPrefixOf` style = style <> " text-xs"
  | otherwise = "cbadge-sm " <> resolve style
  where
    resolve = \case
      s | "badge-" `T.isPrefixOf` s -> s
      s | Just r <- T.stripPrefix "right-" s -> resolve r
      "info-strong" -> "badge-info"
      "info-weak" -> "badge-neutral"
      "error-strong" -> "badge-error"
      "error-weak" -> "badge-4xx"
      "warning-strong" -> "badge-warning"
      "warning-weak" -> "badge-3xx"
      "success-strong" -> "badge-success"
      "success-weak" -> "badge-2xx"
      _ -> "badge-neutral"


-- | Map a summary `field` (left side of `;style⇒value`) to the column path used
-- by the filter-menu (LogItemMenuable). Return Nothing for synthetic/derived
-- fields that don't map to a filterable column.
summaryFilterPath :: Text -> Maybe Text
summaryFilterPath = \case
  "method" -> Just "attributes.http.request.method"
  "status_code" -> Just "attributes.http.response.status_code"
  "status" -> Just "status_code"
  "route" -> Just "attributes.http.route"
  "url" -> Just "attributes.url.path"
  "host" -> Just "attributes.server.address"
  "service" -> Just "resource.service.name"
  "kind" -> Just "kind"
  "duration" -> Just "duration"
  "trace_id" -> Just "context.trace_id"
  "span_id" -> Just "context.span_id"
  "severity_text" -> Just "severity.severity_text"
  -- B3: accept the dotted OTel-style form the schema endpoint advertises so
  -- @severity.text == "ERROR"@ and @severity_text == "ERROR"@ both resolve
  -- to the actual column. Previously only the underscore form mapped.
  "severity.text"; "severity.severity_text"; "level" -> Just "severity.severity_text"
  "name" -> Just "name"
  "db.system" -> Just "attributes.db.system.name"
  "db.query.text" -> Just "attributes.db.query.text"
  "rpc.method" -> Just "attributes.rpc.method"
  "rpc.service" -> Just "attributes.rpc.service"
  "span_name" -> Just "name"
  "session" -> Just "attributes.session.id"
  "user email" -> Just "attributes.user.email"
  "user name" -> Just "attributes.user.full_name"
  _ -> Nothing


-- | Fields whose values can be long (URLs, routes, queries) — truncate to keep
-- the header scannable and surface the full value via tooltip.
summaryFieldIsLong :: Text -> Bool
summaryFieldIsLong f = f `elem` ["url", "route", "resource", "target", "db.query.text", "span_name"]


-- | Render a single `field;style⇒value` element. When the field maps to a
-- known filter path, wraps the pill so clicking opens the LogItemMenuable menu
-- with the path/value pre-filled (same contract as Pages.LogExplorer.LogItem.spanBadge).
renderSummaryElement :: Text -> Html ()
renderSummaryElement seg = case parseSummaryEl seg of
  Just (field, style, value) ->
    let
      -- `badge` centers its content; for long values we want left-anchored truncation so `/foo/...` reads naturally.
      truncCls = if summaryFieldIsLong field then " max-w-sm truncate whitespace-nowrap !justify-start" else ""
      pillCls = summaryStyleClass style <> truncCls
      tooltip = field <> ": " <> value
     in
      case summaryFilterPath field of
        Just path ->
          div_
            [ class_ "relative min-w-0"
            , term "data-field-path" path
            , term "data-field-value" ("\"" <> value <> "\"")
            ]
            $ button_
              [ class_ $ "cursor-pointer " <> pillCls
              , term "data-tippy-content" tooltip
              , term "_" "install LogItemMenuable"
              ]
              (ansiToHtml value)
        Nothing ->
          span_ [class_ pillCls, title_ tooltip] (ansiToHtml value)
  Nothing -> span_ [class_ "text-xs text-textWeak"] $ ansiToHtml seg


-- | Render text containing ANSI SGR escape sequences (@\\ESC[...m@) as styled
-- Lucid HTML, mirroring the @ansi_up.ansi_to_html@ path that
-- @web-components/src/log-list-utils.ts@ uses for log-list summary values.
-- Hot-paths plain text (no ESC) through 'toHtml'. Unknown SGR codes are dropped.
--
-- >>> import Lucid (renderText)
-- >>> renderText (ansiToHtml "plain")
-- "plain"
-- >>> renderText (ansiToHtml "\ESC[31mboom\ESC[0m")
-- "<span class=\"text-textError\">boom</span>"
-- >>> renderText (ansiToHtml "a\ESC[1;32mOK\ESC[0mb")
-- "a<span class=\"font-bold text-textSuccess\">OK</span>b"
-- >>> renderText (ansiToHtml "\ESC[99mx")
-- "x"
-- >>> renderText (ansiToHtml "\ESC[33mwarn")
-- "<span class=\"text-textWarning\">warn</span>"
ansiToHtml :: Text -> Html ()
ansiToHtml t
  | not (T.isInfixOf "\ESC[" t) = toHtml t
  | otherwise = go t ""
  where
    go input cls
      | T.null input = pass
      | otherwise =
          let (plain, rest) = T.breakOn "\ESC[" input
              emitPlain =
                unless (T.null plain)
                  $ if T.null cls then toHtml plain else span_ [class_ cls] (toHtml plain)
           in case T.stripPrefix "\ESC[" rest of
                Nothing -> emitPlain
                Just rest' ->
                  let (codes, after) = T.breakOn "m" rest'
                   in case T.stripPrefix "m" after of
                        Nothing -> emitPlain
                        Just tl -> emitPlain >> go tl (updateCls cls codes)
    updateCls cur codes = stepCodes (mapMaybe (readMaybe @Int . toString) (T.splitOn ";" codes)) cur
    -- Skip 256-color (38/48;5;n) and truecolor (38/48;2;r;g;b) payloads so their
    -- numeric args don't leak back into sgrClass as spurious codes.
    stepCodes [] c = c
    stepCodes (0 : rs) _ = stepCodes rs ""
    stepCodes (38 : 5 : _ : rs) c = stepCodes rs c
    stepCodes (48 : 5 : _ : rs) c = stepCodes rs c
    stepCodes (38 : 2 : _ : _ : _ : rs) c = stepCodes rs c
    stepCodes (48 : 2 : _ : _ : _ : rs) c = stepCodes rs c
    stepCodes (n : rs) c = stepCodes rs $ case sgrClass n of
      Just new -> if T.null c then new else c <> " " <> new
      Nothing -> c
    sgrClass :: Int -> Maybe Text
    sgrClass = \case
      1 -> Just "font-bold"
      2 -> Just "text-textWeak"
      30 -> Just "text-textStrong"
      31 -> Just "text-textError"
      32 -> Just "text-textSuccess"
      33 -> Just "text-textWarning"
      34 -> Just "text-textBrand"
      35 -> Just "text-fuchsia-500"
      36 -> Just "text-cyan-500"
      37 -> Just "text-textStrong"
      90 -> Just "text-textWeak"
      91 -> Just "text-textError"
      92 -> Just "text-textSuccess"
      93 -> Just "text-textWarning"
      94 -> Just "text-textBrand"
      95 -> Just "text-fuchsia-400"
      96 -> Just "text-cyan-400"
      97 -> Just "text-textStrong"
      _ -> Nothing


-- | Render a space-separated `field;style⇒value` string from the DB summary
-- column. Whitespace inside values is lost by design (matches list-row contract).
renderSummaryTags :: Text -> Html ()
renderSummaryTags txt =
  span_ [class_ "inline-flex flex-wrap items-center gap-1"]
    $ forM_ (summaryWords txt) renderSummaryElement


-- | Split a space-joined summary back into its elements. A value may contain spaces
-- (@10.0 min@), so a word without @⇒@ continues the element before it.
--
-- >>> summaryWords "duration;badge-neutral⇒10.0 min kind;text-weak⇒rpc"
-- ["duration;badge-neutral\8658\&10.0 min","kind;text-weak\8658rpc"]
--
-- >>> summaryWords "plain log words"
-- ["plain","log","words"]
summaryWords :: Text -> [Text]
summaryWords = reverse . foldl' step [] . words
  where
    step (prev : acc) w | not ("⇒" `T.isInfixOf` w), "⇒" `T.isInfixOf` prev = (prev <> " " <> w) : acc
    step acc w = w : acc


-- | Render a pre-split summary vector (from Telemetry.generateSummary) as pills.
renderSummaryElements :: V.Vector Text -> Html ()
renderSummaryElements els =
  div_ [class_ "flex flex-wrap items-center gap-1.5 min-w-0"]
    $ V.forM_ els renderSummaryElement


-- | Adapt a summary vector for the log-item detail header:
--   1. drop list-row noise (raw JSON dumps of attributes/resource, redundant protocol);
--   2. drop the row's abbreviated identity — the panel renders the full session\/user\/tenant
--      set from 'Models.Telemetry.Telemetry.rowIdentity' just below, and showing the one
--      identifier the row could afford next to all of them reads as a contradiction;
--   3. strip the `right-` alignment prefix (ml-auto right-alignment is meaningless in a wrapping header);
--   4. dedupe by (field, value) so `status ERROR` doesn't appear twice (left-side + right-side).
summaryForDetailView :: V.Vector Text -> V.Vector Text
summaryForDetailView = V.fromList . ordNubOn key . V.toList . V.mapMaybe step
  where
    skip el = any (`T.isPrefixOf` el) ["attributes;text-textWeak⇒", "resource;text-textWeak⇒", "protocol;", "session;", "user email;", "user name;", "user id;"]
    step el
      | skip el = Nothing
      | otherwise = Just $ case parseSummaryEl el of
          Just (field, style, value) ->
            let style' = fromMaybe style (T.stripPrefix "right-" style)
             in field <> ";" <> style' <> "⇒" <> value
          Nothing -> el
    key el = maybe ("", el) (\(f, _, v) -> (f, v)) (parseSummaryEl el)


-- | Given the subscription start date and current time, returns the UTC
-- timestamp of the start of the current billing cycle. The cycle renews on
-- the same day-of-month as the original start date.
--
-- This is what bounds a usage-reporting window (see the @ReportUsage@ job), so it decides
-- what a customer is charged for. Past the billing day, the cycle started this month:
--
-- >>> let start = UTCTime (fromGregorian 2024 1 15) (secondsToDiffTime 37800)
-- >>> calculateCycleStartDate start (UTCTime (fromGregorian 2024 3 20) 0)
-- 2024-03-15 10:30:00 UTC
--
-- Before it, the cycle is still the previous month's — and in January that is December of
-- the previous year, not month zero:
--
-- >>> calculateCycleStartDate start (UTCTime (fromGregorian 2024 3 10) 0)
-- 2024-02-15 10:30:00 UTC
-- >>> calculateCycleStartDate start (UTCTime (fromGregorian 2024 1 5) 0)
-- 2023-12-15 10:30:00 UTC
--
-- The time of day comes from the subscription, not from @current@, so the window is stable
-- no matter what hour the job happens to run.
--
-- A day-of-month that the target month does not have is clipped rather than rejected, so a
-- subscription started on the 31st still has a cycle start in February:
--
-- >>> let endOfMonth = UTCTime (fromGregorian 2024 1 31) 0
-- >>> calculateCycleStartDate endOfMonth (UTCTime (fromGregorian 2024 3 20) 0)
-- 2024-02-29 00:00:00 UTC
--
-- On the billing day itself the comparison is strict, so the cycle is still reckoned from
-- the previous month and only rolls over the day after:
--
-- >>> calculateCycleStartDate start (UTCTime (fromGregorian 2024 3 15) 0)
-- 2024-02-15 10:30:00 UTC
calculateCycleStartDate :: UTCTime -> UTCTime -> UTCTime
calculateCycleStartDate start current =
  let (_startYear, _startMonth, startDay) = toGregorian $ utctDay start
      (currentYear, currentMonth, currentDay) = toGregorian $ utctDay current
      timeOfDay = timeToTimeOfDay $ utctDayTime start
      cycleStartDay
        | currentDay > startDay = fromGregorian currentYear currentMonth startDay
        | currentMonth == 1 = fromGregorian (currentYear - 1) 12 startDay
        | otherwise = fromGregorian currentYear (currentMonth - 1) startDay
   in UTCTime cycleStartDay (timeOfDayToTime timeOfDay)


-- | The oldest telemetry still retained at @t@ (7 days). Usage cannot be counted past this — the
-- rows are deleted — so a billing window that reaches further back can never be satisfied.
-- Enforced infra-side (TimescaleDB/TimeFusion), not by the app, so this mirrors that setting
-- rather than controlling it.
retentionHorizon :: UTCTime -> UTCTime
retentionHorizon = addUTCTime (-(7 * 86400))


-- | How long a usage window waits for its rows to land before it is counted. Ingest runs
-- behind a row's timestamp under a burst: a daily 950k-row burst stamped over 41 s took ~7 min.
usageSettleTime :: NominalDiffTime
usageSettleTime = 900


-- | Where a usage-reporting window may start: no earlier than the watermark, the
-- billing-cycle boundary, or the retention horizon — whichever is latest.
--
-- The cycle cap stops us charging for a previous cycle. The retention cap is what
-- keeps the job alive: a watermark that falls behind retention asks for telemetry
-- that no longer exists, the scan crawls tombstoned partitions and times out, and
-- the watermark can never advance because the query never finishes. That killed
-- reporting for 2,471 of 2,485 projects between 2026-07-17 and 2026-08-27.
--
-- Clamping only ever moves the start FORWARD, so it can under-count a gap but can
-- never double-charge. The skipped span is already unbillable: its telemetry is
-- deleted and no daily_usage row was ever written for it.
--
-- >>> let t d = UTCTime (fromGregorian 2026 8 d) 0
-- >>> usageWindowStart (t 20) (t 1) (t 27) == t 20   -- watermark inside retention wins
-- True
-- >>> usageWindowStart (t 1) (t 1) (t 27) == t 20    -- stale watermark clamped to now-7d
-- True
-- >>> usageWindowStart (t 25) (t 24) (t 27) == t 25  -- never earlier than the cycle
-- True
usageWindowStart :: UTCTime -> UTCTime -> UTCTime -> UTCTime
usageWindowStart lastReported cycleStart now =
  lastReported `max` cycleStart `max` retentionHorizon now


-- | Drop empty values for @key@ before a form is decoded.
--
-- A tag picker with nothing in it posts @key=@ — one empty value, meaning "none selected".
-- The derived @[UUID]@ decoder reads that as a malformed UUID and rejects the /whole/ form,
-- so creating a dashboard or an alert without assigning a team answered with a bare 400
-- page instead of the toast those handlers raise for every other kind of bad input.
--
-- Only the named key is touched. Dropping empties everywhere would turn a legitimately
-- blank text field into an absent one, which fails a required field for a different reason.
--
-- >>> dropEmptyFormValues "teams" (Form (HM.fromList [("teams", [""])]))
-- fromList []
-- >>> dropEmptyFormValues "teams" (Form (HM.fromList [("teams", ["a", "", "b"])]))
-- fromList [("teams","a"),("teams","b")]
--
-- A blank value under any other key is left alone, and an absent key is not invented:
--
-- >>> dropEmptyFormValues "teams" (Form (HM.fromList [("title", [""])]))
-- fromList [("title","")]
-- >>> dropEmptyFormValues "teams" (Form (HM.fromList [("title", ["x"])]))
-- fromList [("title","x")]
dropEmptyFormValues :: Text -> Form -> Form
dropEmptyFormValues key = Form . HM.adjust (filter (not . T.null)) key . unForm


-- | @deriving (FromForm) via (FormWithOptional '["teams"] MyForm)@ — the derived decoder,
-- with 'dropEmptyFormValues' applied to each of @keys@ first, so an empty value reads as absent.
--
-- Plain @deriving anyclass (FromForm)@ cannot express this: it gives exactly the class
-- default, @genericFromForm defaultFormOptions@, which is the decoder that rejects an
-- empty picker. Everything else stays derived — field names, @Maybe@ handling and
-- repeated values are still whatever the generic instance does.
newtype FormWithOptional (keys :: [Symbol]) a = FormWithOptional a


class KnownSymbols (keys :: [Symbol]) where symbolVals :: Proxy keys -> [Text]
instance KnownSymbols '[] where symbolVals _ = []
instance (KnownSymbol k, KnownSymbols ks) => KnownSymbols (k ': ks) where symbolVals _ = toText (symbolVal (Proxy @k)) : symbolVals (Proxy @ks)


instance (GFromForm a (Rep a), Generic a, KnownSymbols keys) => FromForm (FormWithOptional keys a) where
  fromForm = fmap FormWithOptional . genericFromForm defaultFormOptions . flip (foldr dropEmptyFormValues) (symbolVals (Proxy @keys))


-- | Strip NUL bytes from a 'Text'. Postgres' @jsonb@ rejects NUL in text
-- contexts (SQLSTATE @22P05@); span attributes occasionally carry one (k8s
-- events, base64-flagged fields). The guard makes the common case (no NUL) a
-- single linear scan with no allocation.
scrubNulText :: Text -> Text
scrubNulText t = if T.any (== '\NUL') t then T.filter (/= '\NUL') t else t


-- | A JSON value every store takes, so one row can't fail the batch insert it shares with other
-- tenants: 'scrubNulText' over strings and object keys, a number a double can't hold as its text,
-- and anything nested past 64 levels as its encoded text (TimeFusion refuses 128). Untouched
-- objects keep their underlying 'KeyMap'.
--
-- >>> storableJson (AE.object ["n" AE..= AE.Number 1e400, "ok" AE..= AE.Number 1.5])
-- Object (fromList [("n",String "1.0e400"),("ok",Number 1.5)])
-- >>> let nest n v = foldr ($) v (replicate n (AE.Array . pure))
-- >>> (storableJson (nest 66 "x") == nest 64 (AE.String "[[\"x\"]]"), storableJson (nest 64 "x") == nest 64 "x")
-- (True,True)
storableJson :: AE.Value -> AE.Value
storableJson = go (64 :: Int)
  where
    go depth = \case
      AE.String t -> AE.String (scrubNulText t)
      AE.Number n | isInfinite (toRealFloat @Double n) -> AE.String (show n)
      v@(AE.Array _) | depth <= 0 -> AE.String (encodeText v)
      v@(AE.Object _) | depth <= 0 -> AE.String (encodeText v)
      AE.Array xs -> AE.Array (fmap (go (depth - 1)) xs)
      AE.Object o
        | any (T.any (== '\NUL') . AEK.toText) (AEKM.keys o) ->
            AE.Object
              $ AEKM.fromList
                [(AEK.fromText (scrubNulText (AEK.toText k)), go (depth - 1) v) | (k, v) <- AEKM.toList o]
        | otherwise -> AE.Object (fmap (go (depth - 1)) o)
      v -> v


-- | Browser, operating system and device class of a user agent string. Deliberately a
-- coarse family classifier, not a full UA parser: RUM breakdowns answer "is this
-- Safari-only?" and "is mobile worse?", for which families are exactly enough.
--
-- Order matters everywhere: Edge and Opera embed "Chrome", Chrome embeds "Safari",
-- Android embeds "Linux", and iPads identify as tablets while iPhones are mobile.
--
-- >>> classifyUserAgent "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/151.0.0.0 Safari/537.36 Edg/151.0"
-- ("Edge","Windows","Desktop")
-- >>> classifyUserAgent "Mozilla/5.0 (iPhone; CPU iPhone OS 17_5 like Mac OS X) AppleWebKit/605.1.15 (KHTML, like Gecko) Version/17.5 Mobile/15E148 Safari/604.1"
-- ("Safari","iOS","Mobile")
-- >>> classifyUserAgent "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) HeadlessChrome/130.0.0.0 Safari/537.36"
-- ("Chrome","Linux","Desktop")
-- >>> classifyUserAgent "Mozilla/5.0 (Linux; Android 14; SM-S921B) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/151.0.0.0 Mobile Safari/537.36"
-- ("Chrome","Android","Mobile")
-- >>> classifyUserAgent "curl/8.6.0"
-- ("Other","Other","Desktop")
classifyUserAgent :: Text -> (Text, Text, Text)
classifyUserAgent ua = (browser, os, device)
  where
    has needle = needle `T.isInfixOf` ua
    browser
      | has "Edg/" || has "Edge/" = "Edge"
      | has "OPR/" || has "Opera" = "Opera"
      | has "SamsungBrowser" = "Samsung Internet"
      | has "Firefox/" = "Firefox"
      | has "Chrome/" || has "CriOS/" || has "HeadlessChrome" = "Chrome"
      | has "Safari/" = "Safari"
      | otherwise = "Other"
    os
      | has "Windows" = "Windows"
      | has "iPhone" || has "iPad" || has "iPod" = "iOS"
      | has "Mac OS X" || has "Macintosh" = "macOS"
      | has "Android" = "Android"
      | has "CrOS" = "ChromeOS"
      | has "Linux" || has "X11" = "Linux"
      | otherwise = "Other"
    device
      | has "iPad" || (has "Android" && not (has "Mobile")) = "Tablet"
      | has "Mobile" || has "iPhone" = "Mobile"
      | otherwise = "Desktop"


data Icon = Icon
  { viewBox :: Text
  , attributes :: [(Text, Text)]
  , body :: Text
  }
  deriving stock (Eq, Show)


-- | Look up an embedded SVG icon by style (@"regular"@/@"solid"@) and name.
--
-- Sidebar icons preserve their original viewBoxes and stroke widths:
-- >>> map (\(n, vb) -> (lookupIcon "regular" n <&> (.viewBox)) == Just vb) [("dashboard", "0 0 14 14"), ("explore", "0 0 512 512"), ("bug", "0 0 512 512"), ("web", "0 0 16 15"), ("server", "0 0 512 512"), ("swap", "0 0 640 512"), ("list-check", "0 0 512 512"), ("chart-simple", "0 0 448 512"), ("gear", "0 0 512 512"), ("circle-question", "0 0 16 16")]
-- [True,True,True,True,True,True,True,True,True,True]
-- >>> map (\(n, w) -> maybe False (T.isInfixOf ("stroke-width=\"" <> w <> "\"")) (lookupIcon "regular" n <&> (.body))) [("circle-question", "1.5"), ("server", "48"), ("web", "1.33333")]
-- [True,True,True]
lookupIcon :: Text -> Text -> Maybe Icon
lookupIcon kind name = HM.lookup (kind, name) iconTable


iconTable :: HM.HashMap (Text, Text) Icon
iconTable = HM.fromList $ map fromEmbedded embeddedIcons
  where
    fromEmbedded (kind, name, viewBox, attrs, body) =
      ( (toText kind, toText name)
      , Icon
          { viewBox = toText viewBox
          , attributes = map (bimap toText toText) attrs
          , body = toText body
          }
      )


embeddedIcons :: [(String, String, String, [(String, String)], String)]
embeddedIcons =
  -- Sprite files are compile-time inputs. `RELOAD_ASSETS` watches them in
  -- development, so an added symbol refreshes this table before the page does.
  $( embedIconEntries
       [ ("regular", "static/public/assets/svgs/fa-sprites/regular.svg")
       , ("solid", "static/public/assets/svgs/fa-sprites/solid.svg")
       ]
   )


-- | Addresses an outbound fetch must never reach: loopback, unspecified, RFC 1918, CGNAT,
-- link-local (incl. cloud metadata), benchmarking, multicast/reserved, ULA, and IPv4 spelt
-- as IPv6 (mapped or compatible). Shared by 'safeScrapeUrl' (the literal host) and the probe
-- managers' connect hook (every address the name resolves to).
--
-- >>> map (maybe False internalAddress . readMaybe @IP.IP . toString @Text) ["127.0.0.1", "100.64.0.1", "169.254.169.254", "198.18.0.1", "8.8.8.8", "::", "::ffff:7f00:1", "fe80::1", "2606:4700::1111"]
-- [True,True,True,True,False,True,True,True,False]
internalAddress :: IP.IP -> Bool
internalAddress =
  addressIn
    $ mapMaybe
      (readMaybe . toString @Text)
      ["0.0.0.0/8", "10.0.0.0/8", "100.64.0.0/10", "127.0.0.0/8", "169.254.0.0/16", "172.16.0.0/12", "192.0.0.0/24", "192.168.0.0/16", "198.18.0.0/15", "224.0.0.0/3", "::/127", "fc00::/7", "fe80::/10", "ff00::/8", "64:ff9b::/96"]


-- | Whether an address, or the IPv4 one an IPv6 address embeds (mapped or compatible), is in a range.
--
-- >>> map (addressIn ["127.0.0.0/8", "::1/128"]) ["127.0.0.1", "::ffff:127.0.0.1", "::1", "172.17.0.1"]
-- [True,True,True,False]
addressIn :: [IP.IPRange] -> IP.IP -> Bool
addressIn ranges ip = any inRange ranges || any (addressIn ranges . IP.IPv4) embeddedV4
  where
    inRange = \case
      IP.IPv4Range r | IP.IPv4 a <- ip -> IP.isMatchedTo a r
      IP.IPv6Range r | IP.IPv6 a <- ip -> IP.isMatchedTo a r
      _ -> False
    embeddedV4 = case ip of
      IP.IPv6 a -> case IP.fromIPv6w a of
        (0, 0, 0xffff, w) -> Just (IP.toIPv4w w)
        (0, 0, 0, w) | w > 1 -> Just (IP.toIPv4w w)
        _ -> Nothing
      IP.IPv4 _ -> Nothing


-- | Same scheme, host and port.
--
-- >>> map (sameOrigin "https://a.example.com/metrics") ["https://A.example.com/other?x=1", "http://a.example.com/metrics", "https://a.example.com.evil.io/metrics", "https://a.example.com:8443/metrics", "nonsense"]
-- [True,False,False,False,False]
sameOrigin :: Text -> Text -> Bool
sameOrigin a b = maybe False ((== origin b) . Just) (origin a)
  where
    origin u = parseURI (toString (T.strip u)) <&> \x -> (T.toLower (toText (uriScheme x)), (\au -> (T.toLower (toText (uriRegName au)), uriPort au)) <$> uriAuthority x)


-- | A same-site destination (post-login, post-switch, a palette recent): a path, never a scheme,
-- @//host@ or @/\\host@ (browsers treat both as another origin). Browsers also drop tab, CR and
-- LF from a URL, so @/\t/host@ was @//host@: no control character, space or backslash passes.
--
-- >>> map (safeRedirect . Just) ["/p/x/log_explorer?since=1H", "https://evil.example", "//evil.example", "/\\evil.example", "javascript:alert(1)", ""]
-- ["/p/x/log_explorer?since=1H","/","/","/","/","/"]
-- >>> map (safeRedirect . Just) ["data:text/html,x", "/\t/evil.example", "/\t\\evil.example", "/\n/evil.example", "/\r/evil.example", "/ /evil.example", "/p/x\\y"]
-- ["/","/","/","/","/","/","/"]
safeRedirect :: Maybe Text -> Text
safeRedirect = \case
  Just p | Just rest <- T.stripPrefix "/" p, not ("/" `T.isPrefixOf` rest), T.all (\c -> c > ' ' && c /= '\\' && c /= '\DEL') p -> p
  _ -> "/"


-- | Reject non-http(s) schemes and hosts that resolve to the internal network
-- (loopback, link-local, RFC-1918, ULA, IPv4-mapped IPv6, and obfuscated numeric
-- literals — octal/decimal/short forms), to blunt SSRF via the scrape URL. This vets the
-- literal host; 'System.Config.publicOnly' vets every address a name resolves to at connect.
--
-- >>> map safeScrapeUrl ["https://metrics.example.com/m", "http://10.0.0.1/m", "http://[::ffff:127.0.0.1]/m", "file:///etc/passwd"]
-- [True,False,False,False]
-- >>> map safeScrapeUrl ["http://2130706433/m", "http://0177.0.0.1/m", "http://localhost./m", "http://172.160.0.1/m"]
-- [False,False,False,True]
-- >>> map safeScrapeUrl ["http://0x7f000001/m", "http://0x7f.0x0.0x0.0x1/m"]
-- [False,False]
-- >>> map safeScrapeUrl ["http://[fe9f::1]/m", "http://[fc00::1]/m", "http://[2001:db8::1]/m"]
-- [False,False,True]
safeScrapeUrl :: Text -> Bool
safeScrapeUrl u = case parseURI (toString (T.strip u)) of
  Nothing -> False
  Just uri ->
    T.toLower (toText (uriScheme uri))
      `elem` ["http:", "https:"]
      && not (internalHost (T.toLower (toText (maybe "" uriRegName (uriAuthority uri)))))
  where
    internalHost raw =
      let h = fromMaybe raw (T.stripSuffix "." raw) -- normalise the trailing-dot FQDN form
       in T.null h
            || h
            == "localhost"
            -- A bracketed literal must parse as IPv6; textual prefixes missed [::], [0::1] and
            -- [0:0:0:0:0:ffff:7f00:1].
            || maybe False (maybe True (internalAddress . IP.IPv6) . readMaybe @IP.IPv6 . toString) (T.stripPrefix "[" h >>= T.stripSuffix "]")
            || any internalAddress (readMaybe @IP.IP (toString h))
            || obfuscatedNumericHost h
            || hexNumericHost h
    -- Any all-numeric host that is not a clean 4-octet quad: bare integer (2130706433),
    -- octal octets (0177.0.0.1), or short forms (127.1) — all of which an OS resolver
    -- expands to an internal address.
    obfuscatedNumericHost h =
      not (T.null h)
        && T.all (\c -> isDigit c || c == '.') h
        && maybe True ((/= 4) . length) (traverse octet (T.splitOn "." h))
    -- Reject hex IP literals (0x7f000001, 0x7f.0x0.0x0.0x1): any component is "0x"+hex digits.
    hexNumericHost h = any hexLiteral (T.splitOn "." h)
      where
        hexLiteral p = case T.stripPrefix "0x" p of
          Just rest -> not (T.null rest) && T.all isHexDigit rest
          Nothing -> False
    octet o = do
      guard $ not (T.null o) && (T.length o == 1 || T.head o /= '0') -- reject leading-zero (octal) octets
      n <- readMaybe (toString o) :: Maybe Int
      n <$ guard (n >= 0 && n <= 255)


-- | eTLD+1: @xyz.myshopify.com@ and @abc.myshopify.com@ both become @myshopify.com@.
--
-- A curated multi-part suffix list rather than the full public suffix list — 30 KB of
-- data to make a label prettier is not a trade worth making, and a miss is benign: two
-- peers that could have merged simply stay separate.
--
-- >>> registrableDomain "xyz.myshopify.com"
-- Just "myshopify.com"
-- >>> registrableDomain "api.fezdelivery.co"
-- Just "fezdelivery.co"
-- >>> registrableDomain "shop.example.co.uk"
-- Just "example.co.uk"
-- >>> registrableDomain "redis"
-- Nothing
-- >>> registrableDomain "10.0.0.7"
-- Nothing
registrableDomain :: Text -> Maybe Text
registrableDomain host
  | length labels < 2 = Nothing
  | all (T.all isDigit) labels = Nothing -- an IP literal is not a domain, and never groups
  | length labels > 2 && lastNJoined 2 `S.member` multiPartSuffixes = Just $ lastNJoined 3
  | otherwise = Just $ lastNJoined 2
  where
    labels = T.splitOn "." host
    lastNJoined n = T.intercalate "." $ drop (length labels - n) labels


-- | Two-label public suffixes common enough to matter for our customers. Not exhaustive
-- by design; see 'registrableDomain'.
multiPartSuffixes :: S.Set Text
multiPartSuffixes =
  S.fromList
    $ ["co." <> c | c <- ["uk", "za", "nz", "jp", "kr", "in", "il", "ke", "id", "th"]]
    <> ["com." <> c | c <- ["au", "br", "mx", "ar", "cn", "hk", "sg", "tr", "ng", "gh", "eg", "pk", "my", "ph", "vn", "tw", "ua", "pl", "co", "pe", "ve", "ec"]]
    <> ["org.uk", "ac.uk", "gov.uk", "net.au", "org.au", "ne.jp", "or.jp"]


-- | A new project's name: the company in a work email, else a generic one.
--
-- >>> map suggestProjectName ["jane@acme.io", "tony@gmail.com"]
-- ["Acme","My Project"]
suggestProjectName :: Text -> Text
suggestProjectName = maybe "My Project" (T.toTitle . companyOf) . inferWorkDomain


-- | The company part of a work domain.
--
-- >>> map companyOf ["acme.io", "app.acme.com", "shop.example.co.uk"]
-- ["acme","acme","example"]
companyOf :: Text -> Text
companyOf dom = T.takeWhile (/= '.') $ fromMaybe dom $ registrableDomain dom


-- | Extract a work/company domain from a user's email address, ignoring consumer providers, address
-- relays and universities. People on one work domain share a Slack Connect channel, so a domain
-- strangers share belongs on these lists.
--
-- >>> map inferWorkDomain ["jane@acme.io", "dev@app.acme.com"]
-- [Just "acme.io",Just "app.acme.com"]
-- >>> map inferWorkDomain ["tony@gmail.com", "ana@yahoo.com.br", "max@web.de", "li@cs.mit.edu", "jo@ox.ac.uk", "not-an-email"]
-- [Nothing,Nothing,Nothing,Nothing,Nothing,Nothing]
inferWorkDomain :: Text -> Maybe Text
inferWorkDomain email = case T.splitOn "@" (T.toLower $ T.strip email) of
  [_, dom]
    | not (T.null dom)
    , "." `T.isInfixOf` dom
    , dom `S.notMember` consumerDomains
    , T.takeWhile (/= '.') dom `S.notMember` consumerBrands
    , not $ any (`elem` ["edu", "ac"]) $ drop 1 $ T.splitOn "." dom
    , safeScrapeUrl ("https://" <> dom) ->
        Just dom
  _ -> Nothing
  where
    -- Providers that run one mailbox brand under many country domains.
    consumerBrands = S.fromList @Text ["gmail", "googlemail", "yahoo", "ymail", "rocketmail", "outlook", "hotmail", "live", "msn", "icloud", "proton", "protonmail", "aol", "fastmail", "zohomail", "yandex", "gmx", "tutanota", "mailinator", "yopmail"]
    consumerDomains =
      S.fromList @Text
        ["me.com", "mac.com", "pm.me", "hey.com", "mail.com", "zoho.com", "email.com", "usa.com", "duck.com", "tuta.io", "tuta.com", "tutamail.com", "web.de", "t-online.de", "freenet.de", "orange.fr", "wanadoo.fr", "free.fr", "sfr.fr", "laposte.net", "libero.it", "virgilio.it", "uol.com.br", "bol.com.br", "terra.com.br", "mail.ru", "bk.ru", "list.ru", "inbox.ru", "rambler.ru", "ukr.net", "wp.pl", "o2.pl", "interia.pl", "onet.pl", "seznam.cz", "qq.com", "163.com", "126.com", "sina.com", "foxmail.com", "naver.com", "daum.net", "hanmail.net", "rediffmail.com", "comcast.net", "verizon.net", "att.net", "sbcglobal.net", "bellsouth.net", "cox.net", "charter.net", "btinternet.com", "sky.com", "virginmedia.com", "bigpond.com", "shaw.ca", "rogers.com", "posteo.de", "mailbox.org", "sohu.com", "privaterelay.appleid.com", "users.noreply.github.com", "mozmail.com", "simplelogin.com", "passmail.net", "example.com"]
