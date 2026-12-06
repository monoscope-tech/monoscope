module Pages.Cohorts (CohortsGet (..), cohortsGetH, CohortForm (..), CohortRejection (..), cohortPostH, cohortDeleteH) where

import Data.Default (def)
import Data.Text qualified as T
import Data.UUID qualified as UUID
import Lucid
import Lucid.Htmx
import Models.Apis.Cohorts qualified as Cohorts
import Models.Projects.ProjectMembers qualified as ManageMembers
import Models.Projects.Projects qualified as Projects
import Pages.BodyWrapper (BWConfig (..), PageCtx (..), mkPageCtx)
import Pages.Components (EmptyStateCfg (..), EmptyStateSize (..), FieldCfg (..), FieldSize (..), emptyState_, formField_)
import Pages.Uptime (Redirected (..))
import Pkg.Parser (parseQueryToAST)
import Pkg.Parser.Expr (kqlQuoted)
import Relude
import System.Types (ATAuthCtx, ActionResult, Done, Refusal (..), RespHeaders, act, addRespHeaders, done)
import Web.FormUrlEncoded (FromForm)
import Web.Links (CookieProtectedRoutes (..), LogExplorerRoutes' (..), urls)


data CohortsView = CohortsView {pid :: Projects.ProjectId, cohorts :: [Cohorts.Cohort]}


newtype CohortsGet = CohortsGet (PageCtx CohortsView)


-- | A cohort is the people (attributes.user.id) with an event matching its query in the last N days.
instance ToHtml CohortsGet where
  toHtml (CohortsGet (PageCtx bw v)) = toHtml $ PageCtx bw $ cohorts_ v
  toHtmlRaw = toHtml


cohorts_ :: CohortsView -> Html ()
cohorts_ v = div_ [class_ "mx-auto max-w-5xl space-y-5 p-4"] do
  p_ [class_ "text-sm text-textWeak"] do
    "A cohort is everyone with an event matching its query in the last N days. Filter or break down any query with "
    code_ "attributes.user.id in cohort(\"name\")"
    "."
  form_ [class_ "surface-raised grid items-end gap-2 rounded-xl p-4 md:grid-cols-[1fr_2fr_auto_auto]", hxPost_ (urls.cohortsPost v.pid)] do
    formField_ FieldSm def{placeholder = "trialists"} "Name" "name" True Nothing
    formField_ FieldSm def{placeholder = "name == \"POST /api/signup\""} "Query" "query" True Nothing
    formField_ FieldSm def{placeholder = "30", extraAttrs = [type_ "number", min_ "1", max_ "365", value_ "30"]} "Days" "lookbackDays" True Nothing
    button_ [type_ "submit", class_ "btn btn-sm btn-primary"] "Save cohort"
  section_ [class_ "space-y-2"] do
    h2_ [class_ "text-sm font-semibold text-textStrong"] "Built-in"
    cohortTable_ v.pid [(c, Just about) | (c, about) <- Cohorts.builtinCohorts]
  section_ [class_ "space-y-2"] do
    h2_ [class_ "text-sm font-semibold text-textStrong"] "Saved"
    if null v.cohorts
      then emptyState_ def{size = ESCompact} "No saved cohorts yet" "Save one above, then use it in any query or dashboard."
      else cohortTable_ v.pid [(c, Nothing) | c <- v.cohorts]


-- | A built-in carries what it is for and can't be deleted; a saved cohort can.
cohortTable_ :: Projects.ProjectId -> [(Cohorts.Cohort, Maybe Text)] -> Html ()
cohortTable_ pid rows = table_ [class_ "table table-sm surface-raised rounded-xl"] do
  thead_ $ tr_ $ mapM_ (th_ [] . toHtml @Text) ["Name", "Query", "Window", ""]
  tbody_ $ forM_ rows \(c, about) -> tr_ do
    td_ [class_ "font-medium"] do
      toHtml c.name
      whenJust about $ p_ [class_ "text-xs font-normal text-textWeak"] . toHtml
    td_ [class_ "font-mono text-xs"] $ toHtml c.query
    td_ [class_ "tabular-nums text-textWeak"] $ toHtml $ "Last " <> show @Text c.lookbackDays <> " days"
    td_ [class_ "flex justify-end gap-2"] do
      a_ [class_ "btn btn-xs", href_ $ (urls.logExplorer pid).logExplorerGet (Just $ "attributes.user.id in cohort(" <> kqlQuoted c.name <> ")") Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing] "Explore"
      when (isNothing about) $ button_ [class_ "btn btn-xs btn-ghost text-textError", hxPost_ (urls.cohortDelete pid c.id), hxConfirm_ ("Delete cohort " <> c.name <> "?")] "Delete"


cohortsGetH :: Projects.ProjectId -> ATAuthCtx (RespHeaders CohortsGet)
cohortsGetH pid = do
  (_, _, bw) <- mkPageCtx pid
  addRespHeaders . CohortsGet . PageCtx bw{pageTitle = "Cohorts", menuItem = Just "Product Analytics"} . CohortsView pid =<< Cohorts.cohortsByProject pid


data CohortForm = CohortForm {name :: Text, query :: Text, lookbackDays :: Int}
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


data CohortRejection = MissingName | ReservedName Text | BadQuery Text | BadWindow


instance Refusal CohortRejection where
  refusalMessage = \case
    MissingName -> "A cohort needs a name"
    ReservedName n -> "\"" <> n <> "\" is a built-in cohort; choose another name"
    BadQuery e -> "The query does not parse: " <> e
    BadWindow -> "The window must be between 1 and 365 days"


cohortPostH :: Projects.ProjectId -> CohortForm -> ATAuthCtx (ActionResult CohortRejection Redirected)
cohortPostH pid form = act do
  _ <- ManageMembers.sessionAndProjectAtLeast ManageMembers.PEdit pid
  let name = T.strip form.name
  case parseQueryToAST form.query of
    _ | T.null name -> pure $ Left MissingName
    _ | Cohorts.isBuiltinName name -> pure $ Left $ ReservedName name
    _ | form.lookbackDays < 1 || form.lookbackDays > 365 -> pure $ Left BadWindow
    Left e -> pure $ Left $ BadQuery e
    Right _ -> Right (Redirected (urls.cohortsGet pid) "Cohort saved") <$ Cohorts.upsertCohort pid name (T.strip form.query) form.lookbackDays


cohortDeleteH :: Projects.ProjectId -> UUID.UUID -> ATAuthCtx (RespHeaders (Done Redirected))
cohortDeleteH pid cid = ManageMembers.sessionAndProjectAtLeast ManageMembers.PEdit pid >> Cohorts.deleteCohort pid cid >> done (Redirected (urls.cohortsGet pid) "Cohort deleted")
