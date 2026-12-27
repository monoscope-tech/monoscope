module Models.Projects.DashboardTemplates (Templates, askTemplates, templateList, getDashboardTemplates, loadDashboardFromVM, withCurrentTags, detach, create, duplicate, ReadOnly (..), Editable, editableIn, requireEditable, updateSchema, updateTitle, updateTags, dashboardTemplatesCompiled, templateTab) where

import Control.Lens ((%~), (.~))
import Data.Aeson qualified as AE
import Data.Effectful.Hasql qualified as Hasql
import Data.FileEmbed (embedDir)
import Data.Generics.Labels ()
import Data.Generics.Product.Fields (HasField', field')
import Data.Map.Strict qualified as Map
import Data.Time (UTCTime)
import Data.Vector qualified as V
import Effectful (Eff, IOE, type (:>))
import Effectful.Error.Static (Error)
import Effectful.Reader.Static (Reader, ask)
import GHC.Records (HasField)
import Hasql.Interpolate qualified as HI
import Models.Projects.Dashboards qualified as Dashboards
import Models.Projects.Projects qualified as Projects
import Pkg.Components.Widget qualified as Widget
import Pkg.Parser (TemplateLang (..), fillQueryTemplate)
import Relude hiding (Reader, ask)
import Servant (ServerError)
import System.Config (AuthContext (..), DeploymentEnv (Dev), EnvConfig (..))
import System.FilePath (isExtensionOf)
import System.Types (DB, Refusal (..))
import Web.ApiTypes qualified as ApiT


-- | Only a template may be read-only: a stored schema claiming it is ignored.
loadDashboardFromVM :: [Dashboards.Dashboard] -> Dashboards.DashboardVM -> Maybe Dashboards.Dashboard
loadDashboardFromVM templates dashVM = Dashboards.readOnlyTemplate templates dashVM <|> (dashVM.schema <&> \d -> d{Dashboards.readOnly = Nothing}) <|> find (\d -> d.file == dashVM.baseTemplate) templates


-- | A built-in's row keeps the tags it was created with; its template has today's.
withCurrentTags :: (HasField "baseTemplate" row (Maybe Text), HasField' "tags" row (V.Vector Text)) => [Dashboards.Dashboard] -> row -> row
withCurrentTags templates row = maybe row (\t -> row & field' @"tags" .~ V.fromList (fold t.tags)) $ Dashboards.readOnlyTemplate templates row


-- | An editable copy's row: the dashboard as it renders, cut loose from its template.
detach :: [Dashboards.Dashboard] -> Dashboards.DashboardVM -> Dashboards.DashboardVM
detach templates vm = (withCurrentTags templates vm){Dashboards.baseTemplate = Nothing, Dashboards.schema = loadDashboardFromVM templates vm <&> \d -> d{Dashboards.readOnly = Nothing}}


-- | The copier's own detached copy, outside any repository: a shared (repository, file) key is unique.
duplicate :: (IOE :> es, Reader AuthContext :> es) => Projects.UserId -> UTCTime -> Dashboards.DashboardId -> Dashboards.DashboardVM -> Eff es Dashboards.DashboardVM
duplicate uid now did vm =
  askTemplates <&> \(Templates templates) ->
    let copy = detach templates vm
     in copy
          { Dashboards.id = did
          , Dashboards.createdAt = now
          , Dashboards.updatedAt = now
          , Dashboards.createdBy = uid
          , Dashboards.title = copied $ Dashboards.dashTitle vm.title
          , Dashboards.schema = copy.schema <&> #title %~ Just . copied . fromMaybe "Untitled"
          , Dashboards.starredSince = Nothing
          , Dashboards.homepageSince = Nothing
          , Dashboards.filePath = Nothing
          , Dashboards.fileSha = Nothing
          , Dashboards.gitSyncId = Nothing
          }
  where
    copied = (<> " (Copy)")


-- | Insert a dashboard someone made, logged as theirs.
create :: DB es => Projects.AuditActor -> Dashboards.DashboardVM -> Eff es Dashboards.DashboardVM
create who vm = Dashboards.insert vm <* Projects.logAuditAs who vm.projectId Projects.AEDashboardCreated (Just $ Projects.AuditTarget Projects.ATDashboard vm.id.toText vm.title) Nothing


-- | The one refusal for writing a built-in dashboard; @/api/v1@ answers it as 'ApiT.DashboardReadOnly'.
data ReadOnly = ReadOnly
  deriving stock (Eq, Show)


instance Refusal ReadOnly where refusalMessage _ = ApiT.readOnlyMessage


-- | Proof a dashboard's content may be written; only this module makes one, never for a built-in read-only dashboard.
newtype Editable = Editable Dashboards.DashboardVM


-- | The templates one request loads; only 'askTemplates' makes them, so an empty list cannot grant write access.
newtype Templates = Templates [Dashboards.Dashboard]


templateList :: Templates -> [Dashboards.Dashboard]
templateList (Templates ts) = ts


editableIn :: Templates -> Dashboards.DashboardVM -> Either ReadOnly Editable
editableIn (Templates templates) vm = maybe (Right $ Editable vm) (const $ Left ReadOnly) (Dashboards.readOnlyTemplate templates vm)


-- | For @/api/v1@: a built-in dashboard is the 403 'ApiT.DashboardReadOnly'.
requireEditable :: (Error ServerError :> es, IOE :> es, Reader AuthContext :> es) => Dashboards.DashboardVM -> Eff es Editable
requireEditable vm = askTemplates >>= either (const $ ApiT.refuse ApiT.DashboardReadOnly) pure . (`editableIn` vm)


-- | Replace a dashboard's schema, optionally stamping @updated_at@. In-page widget edits pass
-- 'Nothing' so reordering a chart does not reshuffle the "recently updated" list; git sync and
-- the API pass the sync clock.
updateSchema :: DB es => Editable -> Dashboards.Dashboard -> Maybe UTCTime -> Eff es Int64
updateSchema (Editable vm) dashboard updatedAt =
  Hasql.interpExecute
    $ [HI.sql| UPDATE projects.dashboards SET schema = #{Dashboards.withWidgetIds dashboard} |]
    <> foldMap (\t -> [HI.sql| , updated_at = #{t} |]) updatedAt
    <> [HI.sql| WHERE id = #{vm.id} |]


updateTitle :: DB es => Projects.AuditActor -> Editable -> Text -> Eff es ()
updateTitle who (Editable vm) title = when (title /= vm.title) do
  Hasql.interpExecute_ [HI.sql| UPDATE projects.dashboards SET title = #{title} WHERE id = #{vm.id} |]
  Projects.logAuditAs who vm.projectId Projects.AEDashboardRenamed (Just $ Projects.AuditTarget Projects.ATDashboard vm.id.toText title) (Just $ AE.object ["from" AE..= vm.title])


updateTags :: DB es => Editable -> [Text] -> Eff es ()
updateTags (Editable vm) (V.fromList -> tags) = when (tags /= vm.tags) $ Hasql.interpExecute_ [HI.sql| UPDATE projects.dashboards SET tags = #{tags} WHERE id = #{vm.id} |]


-- Embedded raw and decoded at runtime: a home-module splice here would have to link every page.
-- DashboardTemplatesSpec checks that each template decodes.
dashboardTemplatesCompiled :: [Dashboards.Dashboard]
dashboardTemplatesCompiled = rights [Dashboards.decodeDashboard f bs | (f, bs) <- sortWith fst $(embedDir "static/public/dashboards"), "yaml" `isExtensionOf` f]


-- | One tab of a template for a page that shows that view of the dashboard: @{{var-*}}@ filled and
-- escaped as the dashboard fills them, unset ones blank; groups' children too.
templateTab :: Text -> Text -> [(Text, Text)] -> [Widget.Widget]
templateTab file tabName vars = [fill w | d <- dashboardTemplatesCompiled, d.file == Just file, t <- fold d.tabs, t.name == tabName, w <- t.widgets]
  where
    fill w = w{Widget.query = fillQueryTemplate KqlTemplate params <$> w.query, Widget.sql = fillQueryTemplate SqlTemplate params <$> w.sql, Widget.children = map fill <$> w.children}
    params = Map.fromList [("var-" <> k, v) | (k, v) <- vars]


askTemplates :: (IOE :> es, Reader AuthContext :> es) => Eff es Templates
askTemplates = Templates <$> (getDashboardTemplates . (.config) =<< ask @AuthContext)


-- Reload from disk only in development; deployments always use the compiled templates.
getDashboardTemplates :: IOE :> es => EnvConfig -> Eff es [Dashboards.Dashboard]
getDashboardTemplates config
  | config.environment == Dev && config.liveReloadDashboards = liftIO $ Dashboards.readDashboardsFromDisk "static/public/dashboards"
  | otherwise = pure dashboardTemplatesCompiled
