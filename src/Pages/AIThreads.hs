module Pages.AIThreads (AIPage (..), PolicySaved (..), PromptError (..), NewThreadError (..), TurnError (..), EmptyTitle (..), UnknownTemplate (..), NoReviewClasses (..), EmailOnlyForReports (..), OperationReviewed (..), AIChatForm (..), RoutineForm (..), RoutineTemplateForm (..), RoutineDestinationForm (..), RoutinePolicyForm (..), OperationReviewForm (..), operationReviewPostH, operationGetH, RoutineInstructionsForm (..), TitleForm (..), threadsGetH, threadGetH, routinesGetH, routineRunGetH, routineInstructionsPostH, routineInstallPostH, startThreadPostHWithTools, threadPostHWithTools, threadTitlePostH, threadDeleteH, routinePostH, routinePausePostH, routineCancelPostH, routineResumePostH, routineDestinationPostH, routinePolicyPostH, routineDeleteH, aiSearchH, CopilotForm, CopilotDock (..), RunNow, BrowserAnswer, copilotDockGetH, copilotPostH, copilotBrowserPostH, copilotVisibilityPostH, promptField_, threadUrl) where

import BackgroundJobs qualified
import BackgroundJobs.Types qualified as Jobs
import Data.Aeson qualified as AE
import Data.Aeson.Encode.Pretty qualified as AEP
import Data.Aeson.Types qualified as AET
import Data.ByteString qualified as BS
import Data.CaseInsensitive qualified as CI
import Data.Containers.ListUtils (nubOrdOn)
import Data.Default (def)
import Data.Effectful.UUID qualified as UUID
import Data.List qualified as L
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (addUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.UUID.V5 qualified as UUID5
import Effectful.Concurrent.Async (concurrently)
import Effectful.Error.Static (throwError)
import Effectful.Reader.Static (ask)
import Effectful.Time qualified as Time
import Lucid hiding (for_)
import Lucid qualified
import Lucid.Aria qualified as Aria
import Lucid.Htmx (hxConfirm_, hxDelete_, hxGet_, hxIndicator_, hxPost_, hxSelect_, hxSwap_, hxTarget_, hxTrigger_, hxVals_)
import Lucid.Hyperscript (__)
import Models.Apis.Investigations qualified as Investigations
import Models.Apis.Issues qualified as Issues
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects qualified as Projects
import Pages.BodyWrapper (AiComposerMode (..), BWConfig (..), PageCtx (..), mkAIPageCtx, navTabAttrs, openAiComposerAttr_)
import Pages.Bots.Utils qualified as Bots
import Pages.CodeContext qualified as CodeContext
import Pages.Components (BadgeColor (..), EmptyStateCfg (..), EmptyStateSize (..), IconBadgeSize (..), actionMenu_, disclosure_, emptyState_, iconBadge_, localTimeFmt_, logExplorerUrl, morphTarget_, pollSelfAttrsWith_, toneDot_, tonePill_)
import Pages.Issues qualified as IssuePage
import Pkg.AI qualified as AI
import Pkg.AgentCatalog qualified as Catalog
import Pkg.ChatMessage qualified as LLM
import Pkg.Components.Table (Config (..), EmptyStateAction (..), Features (..), SearchMode (..), Table (..), ZeroState (ZeroState), col, withAttrs)
import Pkg.Components.TimePicker qualified as TimePicker
import Pkg.DeriveUtils (UUIDId (..), WrappedEnumSC (..), encodeEnumSC)
import Relude hiding (ask)
import Servant qualified
import System.Config (AuthContext (..), EnvConfig (..))
import System.Tracing (forkBackgroundFor)
import System.Types (ATAuthCtx, ActionResult, Done, Outcome (..), Refusal (..), RespHeaders, Says (..), act, addErrorToast, addRespHeaders, done)
import Utils (countNoun, encodeText, faSprite_, fmtInt, popoverPanel_, popoverTrigger_, renderMarkdownTocWithPrefix, toUriStr, uiToggle_)
import Web.FormUrlEncoded (FromForm (..), parseAll, parseUnique)
import Web.HttpApiData (FromHttpApiData (..))
import Web.Links
import Web.MCP qualified as MCP


-- | Refusals of the JSON search endpoint; status and body are what the query box reads.
data AISearchError = MalformedSearch | SearchPrompt PromptError | SearchFailed Text


aiSearchH :: Projects.ProjectId -> AE.Value -> ATAuthCtx (RespHeaders AE.Value)
aiSearchH pid requestBody = do
  _ <- Projects.sessionAndProject pid
  authCtx <- ask @AuthContext
  let parsed = AET.parseMaybe (AE.withObject "request" \o -> liftA2 (,) (o AE..: "input") (o AE..:? "timezone")) requestBody
  (inputText, timezoneM) <- parsed `whenNothing` refuse MalformedSearch
  prompt <- either (refuse . SearchPrompt) pure $ normalizeQuery inputText
  either (refuse . SearchFailed) addRespHeaders =<< AI.runNlSearch pid authCtx.config timezoneM prompt
  where
    refuse :: AISearchError -> ATAuthCtx a
    refuse e = addErrorToast toast detail >> throwError status{Servant.errBody = body}
      where
        (toast, detail, status, body) = case e of
          MalformedSearch -> ("Invalid AI search input", Nothing, Servant.err400, "Invalid input format")
          SearchPrompt EmptyPrompt -> ("Please enter a search query", Nothing, Servant.err400, "Empty input")
          SearchPrompt PromptTooLong -> ("Search is limited to 4,000 characters", Nothing, Servant.err400, "Input too long")
          SearchFailed msg -> ("AI search failed", Just msg, Servant.err502, encodeUtf8 msg)


data AIChatForm = AIChatForm
  { query :: Text
  , mode :: ComposerMode
  , intervalMinutes :: Maybe Issues.RoutineInterval
  , allowActions :: Maybe Bool
  , requestId :: Maybe (UUIDId "ai_routine_run")
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


newtype RoutineForm = RoutineForm {intervalMinutes :: Issues.RoutineInterval}
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


newtype RoutineTemplateForm = RoutineTemplateForm {templateKey :: Text}
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


newtype RoutineInstructionsForm = RoutineInstructionsForm {instructions :: Text}
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


newtype RoutineDestinationForm = RoutineDestinationForm {destination :: Issues.RoutineDestination}
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


data RoutinePolicyForm = RoutinePolicyForm Issues.ExecutionPolicy | MissingReviewClasses
  deriving stock (Show)


-- $setup
-- >>> import Relude
-- >>> import Data.Either (isLeft)
-- >>> import Web.FormUrlEncoded (urlDecodeAsForm)
-- >>> import Models.Apis.Issues qualified as Issues
-- >>> import Pkg.AgentCatalog qualified as Catalog


-- | Parse selected review into a nonempty policy before it reaches the handler.
--
-- >>> let decode = urlDecodeAsForm @RoutinePolicyForm
-- >>> decode "policy=autonomous"
-- Right (RoutinePolicyForm Autonomous)
-- >>> case decode "policy=review&reviewClass=project_changes&reviewApprover=editors" of Right (RoutinePolicyForm value) -> value == Issues.ReviewSelected (Catalog.ReviewSelection (one Catalog.ProjectChanges) Catalog.ReviewEditors); _ -> False
-- True
-- >>> decode "policy=review&reviewApprover=editors"
-- Right MissingReviewClasses
-- >>> isLeft (decode "policy=review&reviewClass=unknown&reviewApprover=editors")
-- True
-- >>> isLeft (decode "policy=review&reviewClass=project_changes&reviewApprover=unknown")
-- True
-- >>> isLeft (decode "policy=observe&policy=autonomous")
-- True
instance FromForm RoutinePolicyForm where
  fromForm form =
    parseUnique @Text "policy" form >>= \case
      "review" -> do
        classes <- parseAll "reviewClass" form
        approver <- parseUnique "reviewApprover" form
        case classes of
          [] -> Right MissingReviewClasses
          actionClass : others -> pure $ RoutinePolicyForm $ Issues.ReviewSelected $ Catalog.ReviewSelection (actionClass :| others) approver
      value -> RoutinePolicyForm <$> parseUrlPiece value


newtype OperationReviewForm = OperationReviewForm {decision :: Investigations.ReviewDecision}
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


data ComposerMode = ModeChat | ModeRoutine
  deriving stock (Generic, Read, Show)
  deriving (FromHttpApiData) via WrappedEnumSC 'Nothing "Mode" ComposerMode


data NewThread = NewChat Text | NewRoutine Text Issues.RoutineInterval


-- | The AI page an action leaves the browser on.
data AIPage = ThreadPage Projects.ProjectId (UUIDId "conversation") | RoutinesPage Projects.ProjectId | ThreadsPage Projects.ProjectId
  deriving stock (Eq, Show)


instance Outcome AIPage where
  outcomeRedirect =
    Just . \case
      ThreadPage pid convId -> threadUrl pid convId
      RoutinesPage pid -> urls.aiRoutinesGet pid
      ThreadsPage pid -> urls.aiThreadsGet pid


data PromptError = EmptyPrompt | PromptTooLong
  deriving stock (Eq, Show)


instance Refusal PromptError where
  refusalMessage = \case
    EmptyPrompt -> "Enter a prompt to start."
    PromptTooLong -> "Prompt is limited to 4,000 characters."


data NewThreadError = NewThreadPrompt PromptError | ChatWithInterval | RoutineWithoutInterval
  deriving stock (Eq, Show)


instance Refusal NewThreadError where
  refusalMessage = \case
    NewThreadPrompt e -> refusalMessage e
    ChatWithInterval -> "Chat mode does not accept a routine interval."
    RoutineWithoutInterval -> "Choose a routine interval."


data TurnError = TurnPrompt PromptError | ConversationGone
  deriving stock (Eq, Show)


instance Refusal TurnError where
  refusalMessage = \case
    TurnPrompt e -> refusalMessage e
    ConversationGone -> "This conversation no longer exists."


data EmptyTitle = EmptyTitle
  deriving stock (Eq, Generic, Show)
  deriving (Refusal) via Says "Enter a title." EmptyTitle


data UnknownTemplate = UnknownTemplate
  deriving stock (Eq, Generic, Show)
  deriving (Refusal) via Says "Unknown routine template." UnknownTemplate


data NoReviewClasses = NoReviewClasses
  deriving stock (Eq, Generic, Show)
  deriving (Refusal) via Says "Choose at least one action class for review." NoReviewClasses


data EmailOnlyForReports = EmailOnlyForReports
  deriving stock (Eq, Generic, Show)
  deriving (Refusal) via Says "Only report routines can deliver by email." EmailOnlyForReports


newtype TitleForm = TitleForm {conversationTitle :: Text}
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


threadsGetH :: Projects.ProjectId -> ATAuthCtx (RespHeaders (PageCtx (Html ())))
threadsGetH pid = do
  (_, _, bw) <- mkAIPageCtx pid
  allConversations <- visibleConversations pid
  let pageConfig =
        bw
          { pageTitle = "Conversations"
          , menuItem = Just "AI"
          , conversations = allConversations
          , pageActions = Just $ button_ [type_ "button", Aria.label_ "New chat", class_ "btn btn-sm btn-primary gap-2 active:scale-[0.96] transition-transform", openAiComposerAttr_ ComposerChat] do
              faSprite_ "plus" "regular" "h-3.5 w-3.5"
              span_ [class_ "max-md:hidden"] "New chat"
          }
  addRespHeaders $ PageCtx pageConfig $ conversationsPage_ $ filter Issues.isPersonConversation allConversations
  where
    conversationsPage_ :: [Issues.ConversationSummary] -> Html ()
    conversationsPage_ items = div_ [class_ "h-full overflow-y-auto bg-bgBase"] do
      main_ [class_ "mx-auto max-w-5xl px-4 py-6 sm:px-6 sm:py-8"] do
        p_ [class_ "mb-5 max-w-2xl text-sm text-textWeak"] "Open and manage your project’s AI conversations."
        toHtml
          Table
            { config = def{elemID = "ai-conversations", renderAsTable = True}
            , columns =
                [ col "Conversation" \c -> a_ [href_ $ threadUrl pid c.conversationId, class_ "block rounded-sm font-medium text-textStrong hover:text-textBrand focus-visible:outline-2 focus-visible:outline-offset-2"] $ toHtml c.title
                , col "Last updated" (\c -> time_ [datetime_ $ show c.updatedAt, class_ "text-sm tabular-nums text-textWeak"] $ toHtml $ formatTime defaultTimeLocale "%e %b %Y, %H:%M UTC" c.updatedAt) & withAttrs [class_ "w-48 max-md:hidden"]
                , col "" (\c -> a_ [href_ $ threadUrl pid c.conversationId, Aria.label_ $ "Open " <> c.title, class_ "btn btn-sm btn-ghost btn-square active:scale-[0.96] transition-transform"] $ faSprite_ "arrow-right" "regular" "h-3.5 w-3.5 rtl:-scale-x-100") & withAttrs [class_ "w-16 text-end", Aria.label_ "Actions"]
                ]
            , rows = fromList items
            , features = def{zeroState = Just $ ZeroState "comment" "No conversations yet" "Start a chat to investigate your project’s telemetry." ESNone, search = Just ClientSide, searchPlaceholder = Just "Search conversations"}
            }


routinesGetH :: Projects.ProjectId -> ATAuthCtx (RespHeaders (PageCtx (Html ())))
routinesGetH pid = do
  canEdit <- canEditRoutines pid
  (session, _, bw) <- mkAIPageCtx pid
  role <- currentViewerPermission pid
  (conversations, runs) <- concurrently (visibleConversations pid) (Issues.listVisibleRoutineRuns pid role (Investigations.MemberViewer session.user.id) 50)
  let installed = filter (isJust . (.routineKind)) conversations
      pageConfig =
        bw
          { pageTitle = "Routines"
          , menuItem = Just "AI"
          , conversations
          , pageActions = Just $ button_ [type_ "button", Aria.label_ "New custom routine", class_ "btn btn-sm btn-primary gap-2 active:scale-[0.96] transition-transform", openAiComposerAttr_ ComposerRoutine] do
              faSprite_ "plus" "regular" "h-3.5 w-3.5"
              span_ [class_ "max-md:hidden"] "New custom routine"
          }
  addRespHeaders $ PageCtx pageConfig{pageActions = pageConfig.pageActions <* guard canEdit} $ routinesPage_ canEdit installed runs
  where
    routinesPage_ :: Bool -> [Issues.ConversationSummary] -> [Issues.RoutineRun] -> Html ()
    routinesPage_ canEdit installedRoutines recentRuns = div_ [class_ "h-full overflow-y-auto bg-bgBase"] do
      main_ [class_ "mx-auto max-w-6xl space-y-10 px-4 py-6 sm:px-6 sm:py-8"] do
        p_ [class_ "max-w-2xl text-sm text-textWeak"] "AI tasks that run on a schedule or when something happens in your project. Each run keeps its result here, and reports keep a dated copy."
        section_ [Aria.label_ "Installed routines"] do
          div_ [class_ "mb-2 flex items-baseline justify-between"] do
            h2_ [class_ "text-sm font-semibold text-textStrong"] "Installed"
            span_ [class_ "text-xs text-textWeak tabular-nums"] $ toHtml $ countNoun (length installedRoutines) "routine"
          if null installedRoutines
            then emptyState_ def{icon = Just "clock", size = ESCompact} "No routines installed" "Add a built-in routine below or create one from a conversation."
            else
              toHtml
                Table
                  { config = def{elemID = "ai-routines-installed", renderAsTable = True}
                  , columns =
                      [ col
                          "Routine"
                          ( \r -> a_ [href_ $ threadUrl pid r.conversationId, class_ "block min-w-0 rounded-sm focus-visible:outline-2 focus-visible:outline-offset-2"] do
                              div_ [class_ "line-clamp-2 break-words text-sm font-medium text-textStrong", title_ r.title] $ toHtml r.title
                              div_ [class_ "truncate text-xs text-textWeak"] do
                                toHtml $ routineSchedule r
                                -- Phones drop the Last run column; the outcome is what the list is read for.
                                whenJust ((,) <$> r.routineLastRunAt <*> r.routineLastRunStatus) \(at, status) -> span_ [class_ "mt-0.5 flex flex-wrap items-center gap-x-2 md:hidden"] $ localTimeFmt_ "d MMM" at >> uncurry toneDot_ (runStatus status) >> failedNote_ r
                          )
                          -- Takes the leftover width and clamps, so the narrow columns stay visible on phones.
                          & withAttrs [class_ "w-full max-w-0"]
                      , col "Status" (\r -> uncurry (bool tonePill_ toneDot_ (r.routineActive && isNothing r.routineRunningSince)) (routineStatus r)) & withAttrs [class_ $ "w-28 whitespace-nowrap" <> bool "" " max-md:hidden" canEdit] -- an editor's Pause/Resume already says it
                      , col
                          "Last run"
                          ( \r -> span_ [class_ "flex items-center gap-2 whitespace-nowrap text-xs tabular-nums text-textWeak"] case (r.routineLastRunAt, r.routineLastRunStatus) of
                              (Just at, Just status) -> do
                                localTimeFmt_ "d MMM, HH:mm" at >> uncurry toneDot_ (runStatus status)
                                failedNote_ r
                              _ -> "Not run yet"
                          )
                          & withAttrs [class_ "w-56 max-md:hidden"]
                      , col "Next run" (\r -> span_ [class_ "whitespace-nowrap text-xs tabular-nums text-textWeak"] $ maybe "—" (localTimeFmt_ "d MMM, HH:mm") (r.routineNextRunAt <* guard r.routineActive)) & withAttrs [class_ "w-36 max-lg:hidden"]
                      ]
                        <> [ col
                               ""
                               ( \r -> div_ [class_ "flex items-center justify-end gap-1"] do
                                   let (toggle, toggleLabel) = bool (\p c -> urls.aiRoutineResumePost p c False, "Resume") (urls.aiRoutinePausePost, "Pause") r.routineActive
                                       menuId = "routine-menu-" <> r.conversationId.toText
                                   button_ [hxPost_ $ toggle pid r.conversationId, hxSwap_ "none", type_ "button", class_ "btn btn-xs btn-outline active:scale-[0.96] transition-transform"] $ toHtml @Text toggleLabel
                                   actionMenu_ menuId False [class_ "btn btn-xs btn-ghost btn-square", Aria.label_ $ "More actions for " <> r.title] (faSprite_ "ellipsis" "regular" "h-3.5 w-3.5") [class_ "menu-sm w-52 rounded-box p-1 text-start"] do
                                     when (isJust r.routineRunningSince) $ li_ $ button_ [type_ "button", hxPost_ $ urls.aiRoutineCancelPost pid r.conversationId, hxSwap_ "none", class_ "text-textWarning"] "Stop active runs"
                                     when (isJust r.routineInterval) do
                                       li_ [class_ "menu-title"] "Deliver results"
                                       -- Only report routines email; the rest deliver in app or to Slack.
                                       for_ ([Issues.DestinationConversation] <> [Issues.DestinationEmail | isJust (Issues.reportWindowDays =<< r.templateKey)] <> [Issues.DestinationSlack]) \destination ->
                                         li_ $ button_ [hxPost_ $ urls.aiRoutineDestinationPost pid r.conversationId, hxSwap_ "none", type_ "button", hxVals_ $ encodeText $ AE.object ["destination" AE..= toText (encodeEnumSC @"Destination" destination)], term "aria-pressed" $ bool "false" "true" (r.routineDestination == Just destination)] do
                                           span_ [class_ "w-3"] $ when (r.routineDestination == Just destination) $ faSprite_ "check" "solid" "h-3 w-3"
                                           toHtml $ destinationLabel destination
                                     li_ [class_ "my-1 h-px bg-strokeWeak", role_ "separator"] pass
                                     li_ $ button_ [type_ "button", hxDelete_ $ urls.aiRoutineDelete pid r.conversationId, hxConfirm_ "Delete this routine? Its conversation and past results will be kept.", hxSwap_ "none", class_ "text-textError"] "Delete"
                               )
                               & withAttrs [class_ "w-28 text-end", Aria.label_ "Actions"]
                           | canEdit
                           ]
                  , rows = fromList installedRoutines
                  , features = def
                  }
        -- Each routine row already shows its last run. Runs that went wrong, and runs kept after their
        -- routine was deleted (only reachable from here), get their own lists.
        let runsSection_ :: Text -> Text -> [Issues.RoutineRun] -> Html ()
            runsSection_ sectionId heading sectionRuns = unless (null sectionRuns) $ section_ [Aria.label_ heading] do
              h2_ [class_ "mb-2 text-sm font-semibold text-textStrong"] $ toHtml heading
              showMore_ 5 (runsTable_ . (sectionId <>) . bool "" "-more") sectionRuns
            runsTable_ tableId sectionRuns =
              toHtml
                Table
                  { config = def{elemID = tableId, renderAsTable = True}
                  , columns =
                      [ col
                          "Run"
                          ( \run -> div_ [class_ "min-w-0"] do
                              a_ [href_ $ runUrl pid run.id, class_ "block truncate text-sm font-medium text-textStrong hover:text-textBrand"] do
                                whenJust (mfilter ((/= run.title) . Just) run.routine) \routine -> span_ [class_ "font-normal text-textWeak max-md:block max-md:text-xs"] $ toHtml routine >> span_ [class_ "max-md:hidden"] " · "
                                toHtml $ fromMaybe "Deleted routine" run.title
                              runSummary_ "mt-0.5" run
                          )
                          & withAttrs [class_ "w-full max-w-0"]
                      , col "Outcome" (uncurry tonePill_ . runStatus . (.status)) & withAttrs [class_ "w-32"]
                      , col "Started" (\run -> span_ [class_ "whitespace-nowrap text-xs tabular-nums text-textWeak"] $ localTimeFmt_ "d MMM, HH:mm" run.startedAt) & withAttrs [class_ "w-40 max-sm:hidden"]
                      ]
                  , rows = fromList sectionRuns
                  , features = def{rowLink = Just $ runUrl pid . (.id)}
                  }
            (deleted, current) = L.partition (isNothing . (.title)) recentRuns
        -- A conversation's newest run decides: a retry that succeeded clears it, repeated failures show once.
        runsSection_ "ai-routines-attention" "Needs attention" $ filter (Issues.runFailed . (.status)) $ nubOrdOn (.conversationId) current
        runsSection_ "ai-routines-deleted" "From deleted routines" deleted
        section_ [Aria.label_ "Routine catalog"] do
          h2_ [class_ "text-sm font-semibold text-textStrong"] "Built-in routines"
          p_ [class_ "mt-1 max-w-3xl text-sm text-textWeak"] "Times use the project’s time zone. New routines act within your role without per-action approval; change that under a routine’s Settings. AI usage is billed at your project rate."
          let categories = [minBound .. maxBound]
          nav_ [Aria.label_ "Routine categories", class_ "mt-4 flex flex-wrap gap-2"] $ for_ categories \category ->
            a_ [href_ $ "#" <> categoryId category, class_ "shrink-0 rounded-md border border-strokeWeak bg-bgRaised px-3 py-1.5 text-xs font-medium text-textWeak hover:bg-fillHover hover:text-textStrong"] $ toHtml $ Issues.routineCategoryLabel category
          div_ [class_ "mt-6 space-y-8"] $ for_ categories \category -> section_ [id_ $ categoryId category, class_ "scroll-mt-16"] do
            h3_ [class_ "mb-3 text-sm font-semibold text-textStrong"] $ toHtml $ Issues.routineCategoryLabel category
            div_ [class_ "grid gap-4 md:grid-cols-2 xl:grid-cols-3"] $ for_ (filter ((== category) . (.category)) Issues.routineTemplates) templateCard_
      where
        failedNote_ r = failedRuns_ $ filter (\run -> r.conversationId `elem` (run.conversationId : toList run.routineConversation)) recentRuns
        categoryId = ("routine-category-" <>) . T.toLower . T.replace " " "-" . Issues.routineCategoryLabel
        templateCard_ template = do
          let added = template.key `elem` mapMaybe (.templateKey) installedRoutines
          article_ [id_ $ "routine-" <> template.key, class_ "scroll-mt-16 flex flex-col rounded-xl border border-strokeWeak bg-bgRaised p-4 transition-[border-color,box-shadow] duration-150 hover:border-strokeStrong hover:shadow-md"] do
            div_ [class_ "flex min-h-8 items-center justify-between gap-3"] do
              div_ [class_ "flex min-w-0 items-center gap-2"] do
                let (tone, icon) = categoryBadge template.category
                iconBadge_ IconXs tone icon
                h4_ [class_ "truncate text-sm font-medium text-textStrong"] $ toHtml template.title
              if added
                then span_ [class_ "inline-flex shrink-0 items-center gap-1.5 text-xs font-medium text-textSuccess"] $ faSprite_ "check" "solid" "h-3 w-3" >> "Added"
                else when canEdit $ form_ [hxPost_ $ urls.aiRoutineInstallPost pid, hxSwap_ "none", class_ "shrink-0"] do
                  input_ [type_ "hidden", name_ "templateKey", value_ template.key]
                  button_ [type_ "submit", Aria.label_ $ "Add " <> template.title, class_ "btn btn-sm gap-1.5 hover:border-strokeBrand-strong hover:text-textBrand active:scale-[0.96] transition-[color,border-color,scale]"] $ faSprite_ "plus" "regular" "h-3 w-3" >> "Add"
            p_ [class_ "mt-3 -indent-[0.4em] text-sm leading-6 text-textStrong text-pretty"] $ toHtml $ "“" <> template.ask <> "”"
            p_ [class_ "mt-2 mb-4 text-xs text-textWeak"] $ toHtml $ Issues.routineScheduleLabel template.schedule <> " · " <> case template.reportWhen of
              Issues.ReportAlways -> "reports every run"
              Issues.ReportFindings -> "reports only when it finds something"
              Issues.ReportWrites -> "reports only when it changes something"
            ul_ [Aria.label_ "Uses", class_ "mt-auto flex flex-wrap gap-1.5 border-t border-strokeWeak pt-3"] $ for_ template.signals \signal -> do
              let (icon, label, color) = signalChip signal
              li_ [class_ "inline-flex items-center gap-1.5 rounded-md bg-fillWeak px-2 py-1 text-xs text-textWeak"] $ faSprite_ icon "regular" ("h-3 w-3 shrink-0 " <> color) >> label
        signalChip = \case
          Issues.SignalLogs -> ("file-lines", "Logs", "text-iconBrand")
          Issues.SignalTraces -> ("list-tree", "Traces", "text-iconBrand")
          Issues.SignalMetrics -> ("chart-line", "Metrics", "text-iconBrand")
          Issues.SignalEndpoints -> ("diagram-project", "Endpoints", "text-iconBrand")
          Issues.SignalVersions -> ("code-branch", "Versions", "text-iconBrand")
          Issues.SignalIssues -> ("bug", "Issues", "text-iconError")
          Issues.SignalIncidents -> ("triangle-exclamation", "Incidents", "text-iconError")
          Issues.SignalSecurity -> ("lock", "Security logs", "text-iconError")
          Issues.SignalMonitors -> ("bell", "Monitors", "text-iconWarning")
        categoryBadge = \case
          Issues.CategoryReliability -> (BrandBadge, "shield-check")
          Issues.CategoryTelemetryQuality -> (SuccessBadge, "server")
          Issues.CategoryDelivery -> (BrandBadge, "rocket")
          Issues.CategoryIncidents -> (ErrorBadge, "triangle-exclamation")
          Issues.CategoryCost -> (WarningBadge, "chart-line")
          Issues.CategorySecurity -> (ErrorBadge, "lock")


threadGetH :: Projects.ProjectId -> UUIDId "conversation" -> Maybe Issues.ArtifactKey -> Maybe Text -> ATAuthCtx (RespHeaders (PageCtx (Html ())))
threadGetH pid convId docM = threadPageGetH pid convId docM Nothing


threadPageGetH :: Projects.ProjectId -> UUIDId "conversation" -> Maybe Issues.ArtifactKey -> Maybe Issues.RoutineRun -> Maybe Text -> ATAuthCtx (RespHeaders (PageCtx (Html ())))
threadPageGetH pid convId docM runM hxTarget = do
  requestId <- UUIDId <$> UUID.genUUID
  canEdit <- canEditRoutines pid
  (sess, _, bw) <- mkAIPageCtx pid
  viewerPermission <- currentViewerPermission pid
  for_ (convId : map (.conversationId) (maybeToList runM)) $ authorizeConversation pid
  -- The open document's refresh keeps only #ai-document (htmx 4 sends `tag#id`), so skip what it discards.
  let unlessRefresh :: Applicative f => f [a] -> f [a]
      unlessRefresh q = if any ("#ai-document" `T.isSuffixOf`) hxTarget then pure [] else q
  (conversations, (conversationM, (selectedMessages, artifacts))) <-
    concurrently
      (unlessRefresh $ visibleConversations pid)
      $ concurrently (Issues.getConversation pid convId)
      $ concurrently (unlessRefresh $ Issues.selectChatHistory pid convId) (Issues.listArtifacts pid convId docM)
  instructions <- Issues.getRoutineInstructions pid convId
  unless (any ("#ai-document" `T.isSuffixOf`) hxTarget) $ for_ conversationM \c -> Projects.recordView sess.user.id pid Projects.VKThread convId.toText c.title (threadUrl pid convId)
  runs <- Issues.listConversationRuns pid convId 20
  -- A report routine's latest result reads as its digest, each highlight beside its own chart.
  reportM <- case (find ((== Issues.RunSucceeded) . (.status)) runs, any ("#ai-document" `T.isSuffixOf`) hxTarget) of
    (Just run, False)
      | Just window <- (`Issues.reportWindow` run.startedAt) <$> (Issues.reportWindowDays =<< (.templateKey) =<< conversationM) ->
          Issues.getRoutineRunEvidence pid run.id <&> \evidence -> fst <$> (AI.reportRunAnswer pid window =<< AET.parseMaybe AE.parseJSON =<< (.findings) =<< evidence)
    _ -> pure Nothing
  runContent <- forM runM \run -> do
    evidence <- Issues.getRoutineRunEvidence pid run.id >>= maybe (throwError Servant.err404) pure
    requestedBy <- maybe (pure Nothing) Projects.userById evidence.requestedBy
    runArtifacts <- Issues.listRunArtifacts pid run.id
    operations <- Investigations.listOperations @AI.OperationPolicy pid run.id
    fixEvidence <- case run.source of
      Issues.FixRun identifier | run.status == Issues.RunSucceeded && viewerPermission >= ProjectMembers.PAdmin -> Just <$> CodeContext.issueFixEvidenceH pid identifier
      (Issues.ScheduledRun; Issues.TriggeredRun{}; Issues.InteractiveRun{}; Issues.ConversationRun{}; Issues.FixRun{}) -> pure Nothing
    -- Only a member's decision counts ('Investigations.decideOperationReview'), so a super admin sees no Approve/Deny.
    reviewer <- ProjectMembers.getUserPermission pid sess.user.id
    pure $ runView_ (isNothing conversationM) run evidence requestedBy runArtifacts viewerPermission reviewer operations fixEvidence
  let activeId = (.conversationId) <$> conversationM
      messages = bool [] selectedMessages (isJust conversationM)
      -- 'latest-result' mirrors the newest run, already shown as the latest result and under Runs.
      docs = filter ((/= "latest-result") . toText . (.key)) $ bool [] artifacts (isJust conversationM)
      openDoc = find (isJust . (.content)) docs
      routineM = conversationM >>= \conversation -> (conversation,) <$> conversation.routineInterval
      pageConfig =
        bw
          { pageTitle = maybe "AI" (.title) conversationM
          , menuItem = Just "AI"
          , activeConversationId = activeId
          , conversations
          , pageActions =
              conversationM >>= \conversation -> case Issues.conversationIssueId conversation of
                Just issueId -> Just $ a_ ([href_ $ (urls.issues pid).detailGet issueId Nothing Nothing Nothing Nothing Nothing Nothing, class_ "btn btn-sm btn-ghost gap-2 active:scale-[0.96] transition-transform", Aria.label_ "View issue"] <> navTabAttrs) do
                  faSprite_ "bug" "regular" "h-3.5 w-3.5"
                  span_ [class_ "max-md:hidden"] "View issue"
                Nothing -> scheduleControl_ conversation.conversationId routineM <$ guard (canEdit && conversation.conversationType == Issues.CTWeb && (isNothing conversation.routineKind || isJust conversation.routineInterval))
          }
  addRespHeaders $ PageCtx pageConfig $ threadPage_ requestId canEdit instructions runs reportM runContent conversationM pid activeId routineM (maybe True (isNothing . Issues.conversationIssueId) conversationM) messages docs openDoc
  where
    runErrorTone = \case
      Issues.RunFailed -> "text-textError"
      Issues.RunTimedOut -> "text-textWarning"
      (Issues.RunRunning; Issues.RunSucceeded; Issues.RunNoFindings; Issues.RunCancelled) -> "text-textWeak"
    runStatusId :: Issues.RoutineRun -> Text
    runStatusId run = "routine-run-status-" <> run.id.toText
    cardDisclosure_ :: [Attribute] -> Text -> Html () -> Html () -> Html ()
    cardDisclosure_ attrs bodyCls summary = disclosure_ (class_ "rounded-xl border border-strokeWeak bg-bgRaised" : attrs) "gap-2 rounded-xl px-4 py-3 text-sm font-medium text-textStrong hover:bg-fillHover focus-visible:outline-2 focus-visible:-outline-offset-2" summary . div_ [class_ $ "border-t border-strokeWeak p-4" <> bodyCls]

    runView_ :: Bool -> Issues.RoutineRun -> Issues.RoutineRunEvidence -> Maybe Projects.User -> [Issues.AIArtifact] -> ProjectMembers.Permissions -> Maybe ProjectMembers.Permissions -> [Investigations.OperationEntry AI.OperationPolicy] -> Maybe (Html ()) -> Html ()
    runView_ retained run evidence requestedBy artifacts viewerPermission reviewer operations fixEvidence =
      section_
        ([id_ "routine-run", class_ "space-y-5"] <> bool [] (pollSelfAttrsWith_ "outerMorph" "routine-run" (urls.aiRoutineRunGet pid run.id (Just convId)) "every 5s" <> [term "hx-select-oob" $ "#" <> runStatusId run <> ":outerHTML"]) (run.status == Issues.RunRunning))
        do
          header_ [class_ "space-y-2"] do
            div_ [class_ "flex items-baseline justify-between gap-3"] do
              h2_ [class_ "min-w-0 text-base font-semibold text-textStrong break-words"] $ toHtml $ fromMaybe "Run" run.title
              when (run.conversationId /= convId) $ a_ [href_ $ threadUrl pid run.conversationId, class_ "shrink-0 text-xs font-medium text-textBrand hover:underline"] "Open thread"
            div_ [class_ "flex flex-wrap items-center gap-x-3 gap-y-1 text-xs text-textWeak sm:gap-x-2 sm:[&>*+*]:before:me-2 sm:[&>*+*]:before:text-textDisabled sm:[&>*+*]:before:content-['·']"] do
              span_ [role_ "status"] $ uncurry tonePill_ $ runStatus run.status
              span_ [class_ "tabular-nums"] $ localTimeFmt_ "d MMM yyyy, HH:mm" run.startedAt
              span_ $ toHtml $ case run.source of
                (Issues.InteractiveRun _; Issues.ConversationRun _) -> "Web request"
                Issues.FixRun{} -> "Code fix"
                Issues.ScheduledRun -> "Scheduled"
                Issues.TriggeredRun (Issues.SlackMessage _) -> "Slack request"
                Issues.TriggeredRun (Issues.SlackCommand _) -> "Slack command"
                Issues.TriggeredRun (Issues.PullRequestReview _) -> "Pull request"
                Issues.TriggeredRun (Issues.IssueEnrichment _) -> "New issue"
                Issues.TriggeredRun (Issues.IncidentEvent _ _) -> "Incident event"
              when (run.attempt > 1) $ span_ $ toHtml $ "Attempt " <> show @Text run.attempt
              span_ [title_ "Role upgrades apply to new requests. Current access can restrict this run further."] $ toHtml $ "Role limit: " <> toText (encodeEnumSC @"P" evidence.permissionCeiling)
              whenJust requestedBy $ \user -> do
                let name = T.strip $ user.firstName <> " " <> user.lastName
                span_ [class_ "min-w-0 break-words"] $ toHtml $ "Requested by " <> if T.null name then CI.original user.email else name
          sequence_ fixEvidence
          whenJust run.error $ p_ [class_ $ "rounded-lg border border-strokeWeak p-4 text-sm break-words " <> runErrorTone run.status, role_ "status"] . toHtml
          -- A scheduled run's request is its instructions, already one disclosure below.
          whenJust (mfilter ((/= evidence.instructions) . Just) evidence.input) $ \input -> section_ [Aria.label_ "Run request"] do
            h2_ [class_ "mb-2 text-sm font-semibold text-textStrong"] "Request"
            p_ [class_ "whitespace-pre-wrap break-words text-sm text-textStrong"] $ toHtml input
          cardDisclosure_ [term "hx-morph-skip" ""] "" (case run.source of Issues.FixRun{} -> "Fix workflow"; (Issues.ScheduledRun; Issues.TriggeredRun{}; Issues.InteractiveRun{}; Issues.ConversationRun{}) -> "Instructions used for this run") do
            p_ [class_ "whitespace-pre-wrap break-words text-sm text-textWeak"] $ toHtml $ fromMaybe (case run.source of Issues.FixRun{} -> "The fix must reproduce the issue, pass the retained regression, and pass independent review."; (Issues.ScheduledRun; Issues.TriggeredRun{}; Issues.InteractiveRun{}; Issues.ConversationRun{}) -> "This run predates instruction snapshots.") evidence.instructions
            whenJust evidence.templateVersion $ \version -> p_ [class_ "mt-2 text-xs text-textWeak"] $ toHtml $ "Template version " <> show @Text version
          unless (null operations) $ section_ [Aria.label_ "Action history", class_ "space-y-3"] do
            div_ [class_ "flex items-center justify-between gap-3"] do
              h2_ [class_ "text-sm font-semibold text-textStrong"] "Action history"
              let refresh = urls.aiRoutineRunGet pid run.id (Just convId)
              a_ ([href_ refresh, hxGet_ refresh, term "hx-preload" "false", class_ "btn btn-xs btn-ghost"] <> morphTarget_ "routine-run") "Refresh actions"
            p_ [class_ "text-xs text-textWeak"] "Most recent 200 actions for this request, including unresolved earlier actions. A saved response can contain a tool error."
            for_ operations \operation -> article_ [id_ $ "operation-" <> operation.id.toText, class_ "space-y-2 rounded-lg border border-strokeWeak p-3"] do
              div_ [class_ "flex flex-wrap items-center justify-between gap-2"] do
                code_ [class_ "min-w-0 break-all text-sm text-textStrong"] $ toHtml $ T.replace "_" " " $ Catalog.operationName operation.proposal.call
                uncurry tonePill_ $ case operation.outcome of
                  Investigations.OperationRefused Investigations.ReviewDeclined -> (NeutralBadge, "Declined")
                  Investigations.OperationRefused Investigations.ReviewRequestEnded -> (NeutralBadge, "Request ended")
                  Investigations.OperationRefused Investigations.ReviewAuthorityWithdrawn -> (WarningBadge, "Approval withdrawn")
                  Investigations.OperationRefused Investigations.ReviewTimedOut -> (WarningBadge, "Review expired")
                  Investigations.OperationUnstarted -> case operation.review of
                    Investigations.NoReview -> (NeutralBadge, "Not started")
                    Investigations.ReviewPending{} -> (BrandBadge, "Awaiting review")
                    Investigations.ReviewResolved _ receipt -> case receipt.decision of
                      Investigations.ReviewApproved -> (BrandBadge, "Approved")
                      Investigations.ReviewRejected -> (NeutralBadge, "Declined")
                  Investigations.OperationRunning -> (BrandBadge, "Awaiting outcome")
                  Investigations.OperationUnknown -> (WarningBadge, "Outcome uncertain")
                  Investigations.OperationReturned{} -> (NeutralBadge, "Response saved")
              case operation.outcome of
                Investigations.OperationRefused reason -> p_ [class_ "text-sm text-textWeak"] $ toHtml $ Investigations.reviewRefusalMessage reason
                (Investigations.OperationUnstarted; Investigations.OperationRunning; Investigations.OperationUnknown; Investigations.OperationReturned{}) -> pass
              when (case operation.outcome of Investigations.OperationUnknown -> True; (Investigations.OperationUnstarted; Investigations.OperationRunning; Investigations.OperationReturned{}; Investigations.OperationRefused{}) -> False)
                $ p_ [class_ "text-sm text-textWeak"] "No result was retained. This action was not repeated. It may still complete."
              let required = MCP.minimumPermission operation.proposal.policy.capability
              if viewerPermission >= required
                then disclosure_ [class_ "text-sm text-textWeak"] "font-medium text-textStrong" "Proposal and outcome" do
                  pre_ [class_ "mt-2 max-h-64 overflow-auto whitespace-pre-wrap break-words text-xs"] $ toHtml $ preview operation.proposal
                  pre_ [class_ "mt-2 max-h-64 overflow-auto whitespace-pre-wrap break-words text-xs"] $ toHtml $ preview operation.outcome
                  when (operation.review /= Investigations.NoReview) $ pre_ [class_ "mt-2 max-h-64 overflow-auto whitespace-pre-wrap break-words text-xs"] $ toHtml $ preview operation.review
                else p_ [class_ "text-xs text-textWeak"] $ toHtml $ "Action details require " <> toText (encodeEnumSC @"P" required) <> " permission."
              when (run.status == Issues.RunRunning) $ case operation.outcome of
                Investigations.OperationUnstarted -> case operation.review of
                  Investigations.ReviewPending request -> do
                    p_ [class_ "text-xs text-textWeak"] do
                      "Review deadline: "
                      localTimeFmt_ "MMM d, HH:mm" request.expiresAt
                    when (any (>= max required (Catalog.approverPermission request.approver)) reviewer)
                      $ form_
                        [ hxPost_ $ urls.aiOperationReviewPost pid operation.id
                        , data_ "human-confirm" ""
                        , hxTarget_ "closest #routine-run"
                        , hxSelect_ "#routine-run"
                        , hxSwap_ "outerMorph"
                        , term "hx-disable" $ "#operation-" <> operation.id.toText <> " button"
                        , [__|on htmx:response:error or htmx:error
                          send errorToast(value: ['Could not confirm the decision. Refresh actions to check its status.']) to <body/>|]
                        , class_ "flex flex-wrap gap-2"
                        ]
                        do
                          button_ [type_ "submit", name_ "decision", value_ "approved", class_ "btn btn-sm btn-primary"] "Approve action"
                          button_ [type_ "submit", name_ "decision", value_ "rejected", class_ "btn btn-sm btn-ghost"] "Decline action"
                  (Investigations.NoReview; Investigations.ReviewResolved{}) -> pass
                (Investigations.OperationRunning; Investigations.OperationUnknown; Investigations.OperationReturned{}; Investigations.OperationRefused{}) -> pass
              time_ [datetime_ $ show operation.createdAt, class_ "text-xs text-textWeak"] $ localTimeFmt_ "MMM d, HH:mm" operation.createdAt
              when (operation.runId /= run.id)
                $ a_ [href_ $ runUrl pid operation.runId, class_ "ms-3 text-xs text-textBrand hover:underline"] "View original attempt"
          for_ (evidence.findings >>= AET.parseMaybe (AE.parseJSON @AI.AgenticChatResult)) $ \answer ->
            for_ (rightToMaybe $ AI.parseAgenticResponse answer) $ \response -> do
              let widgets = AI.runWidgets (Just run.startedAt) response
              unless (null widgets) $ section_ [Aria.label_ "Run visualizations", class_ "space-y-3"] do
                h2_ [class_ "text-sm font-semibold text-textStrong"] "Visualizations"
                IssuePage.aiChatWidgets_ pid ("ai-run-" <> run.id.toText <> "-") widgets (Just answer.toolCalls)
          section_ [Aria.label_ "Run artifacts", class_ "space-y-4"] do
            h2_ [class_ "text-sm font-semibold text-textStrong"] "Artifacts"
            if null artifacts
              then p_ [class_ "text-sm text-textWeak"] $ if run.status == Issues.RunRunning then "Artifacts will appear when this run finishes." else "This run did not produce an artifact."
              else for_ artifacts \artifact -> article_ [class_ "border-t border-strokeWeak pt-4"] do
                h3_ [class_ "font-medium text-textStrong break-words"] $ toHtml artifact.title
                div_ [class_ "prose prose-sm mt-4 max-w-none break-words overflow-x-auto"] $ fst $ renderMarkdownTocWithPrefix ("ai-run-" <> run.id.toText <> "-" <> toText artifact.key <> "-") $ fromMaybe "" artifact.content
          for_ ([("Findings", evidence.findings), ("Tool results", evidence.actions)] :: [(Text, Maybe AE.Value)]) \(title, value) -> whenJust value $ cardDisclosure_ [] "" (toHtml title) . pre_ [class_ "max-h-96 overflow-auto whitespace-pre-wrap break-words text-xs text-textWeak"] . toHtml @Text . decodeUtf8 . AEP.encodePretty
          when retained $ p_ [class_ "text-sm text-textWeak"] "This conversation was deleted. Its run and artifacts are retained here."
      where
        preview value =
          let text = decodeUtf8 @Text $ AE.encode value
           in if T.length text <= 8192 then text else T.take 4000 text <> "\n[… preview truncated; full evidence is retained …]\n" <> T.takeEnd 4000 text

    scheduleControl_ :: UUIDId "conversation" -> Maybe (Issues.ConversationSummary, Issues.RoutineInterval) -> Html ()
    scheduleControl_ conversationId routineState = details_ [class_ "relative group/routine"] do
      summary_ [class_ "btn btn-sm btn-ghost list-none gap-2 cursor-pointer"] do
        faSprite_ "clock" "regular" "h-3.5 w-3.5"
        span_ [class_ "max-md:hidden"] $ toHtml $ maybe "Schedule" (\(conversation, interval) -> bool "Paused" (Issues.routineCadence interval) conversation.routineActive) routineState
      div_ [class_ "absolute end-0 top-full z-30 mt-2 w-64 rounded-xl border border-strokeWeak bg-bgRaised p-3 shadow-lg"] do
        form_ [class_ "space-y-3", hxPost_ $ urls.aiRoutinePost pid conversationId, hxSwap_ "none"] do
          label_ [class_ "block text-xs font-medium text-textStrong"] "Run every"
          div_ [class_ "flex items-center gap-2"] do
            input_ [type_ "number", name_ "intervalMinutes", min_ "5", max_ "10080", value_ $ maybe "1440" (show . Issues.routineIntervalMinutes . snd) routineState, class_ "input input-sm min-w-0 grow text-base sm:text-xs", Aria.label_ "Routine interval in minutes"]
            span_ [class_ "text-xs text-textWeak"] "minutes"
          p_ [class_ "text-xs text-textWeak"] "New routines act automatically within your current role. Existing routine policies stay unchanged."
          button_ [type_ "submit", class_ "btn btn-sm btn-primary w-full active:scale-[0.96] transition-transform"] "Save routine"
        when (any ((.routineActive) . fst) routineState) $ form_ [class_ "mt-3 border-t border-strokeWeak pt-2", hxPost_ $ urls.aiRoutinePausePost pid conversationId, hxSwap_ "none"] $ button_ [type_ "submit", class_ "btn btn-sm btn-ghost w-full active:scale-[0.96] transition-transform"] "Pause routine"

    threadPage_ :: UUIDId "ai_routine_run" -> Bool -> Maybe Text -> [Issues.RoutineRun] -> Maybe AI.ReportDigest -> Maybe (Html ()) -> Maybe Issues.ConversationSummary -> Projects.ProjectId -> Maybe (UUIDId "conversation") -> Maybe (Issues.ConversationSummary, Issues.RoutineInterval) -> Bool -> [Issues.AIChatMessage] -> [Issues.AIArtifact] -> Maybe Issues.AIArtifact -> Html ()
    threadPage_ requestId canEdit instructions runs reportM runContent conversationM projectId activeConversationIdM routineM allowActionUi messages docs openDoc = div_ [id_ "ai-conversation", class_ "group/conversation relative h-full min-h-0 flex bg-bgBase"] do
      div_ [class_ "min-w-0 grow flex flex-col max-lg:group-has-[[data-open]]/conversation:hidden"] do
        div_ [id_ "ai-thread-messages", class_ "min-h-0 grow overflow-y-auto"] do
          div_ [class_ "max-w-3xl mx-auto px-5 py-6 space-y-8"] do
            for_ conversationM \conversation -> when (isJust conversation.routineKind) $ routineOverview_ conversation
            -- A chat lists its documents first; a routine leads with its result, then its history.
            unless (null docs || isRoutine) documentsNav_
            div_
              ([id_ "ai-thread-results", class_ "space-y-8"] <> bool [] (pollSelfAttrsWith_ "outerMorph" "ai-thread-results" threadHref "every 2s" <> [term "hx-select-oob" "#pageTitleText:outerHTML"]) (any ((== Issues.RunRunning) . (.status)) runs))
              do
                -- A routine reads as its latest result (plus the question that prompted it); older ones live under Runs below.
                let definingPrompt m = m.role == Issues.ChatUser && Just (T.strip m.content) == (T.strip <$> instructions)
                    (afterLatest, fromLatest) = break ((== Issues.ChatAssistant) . (.role)) $ reverse $ filter (not . definingPrompt) messages
                    asked = takeWhile ((== Issues.ChatUser) . (.role)) $ drop 1 fromLatest
                    shown = if isRoutine then reverse (afterLatest <> take 1 fromLatest <> asked) else messages
                    -- A report replaces its own result message; questions asked after it still show.
                    followUps digest = let md = AI.digestMarkdown digest [] in reverse $ takeWhile ((/= md) . (.content)) $ reverse messages
                case reportM of
                  Just digest -> do
                    reportView_ digest
                    let asked' = followUps digest
                    unless (null asked') $ IssuePage.aiChatHistoryView_ artifactLinkAttrs projectId asked'
                  Nothing
                    -- A routine's result is a record, not a chat turn: no avatar gutter.
                    | hasVisibleHistory shown -> section_ ([Aria.label_ "Results"] <> [class_ "[&_[data-chat-avatar]]:hidden [&_[data-chat-indent]]:ml-0 [&>h2+div]:pt-0" | isRoutine]) do
                        -- Most runs of a findings-only routine publish nothing, so the result's own time says how fresh it is.
                        when isRoutine $ h2_ [class_ "mb-2 flex flex-wrap items-baseline gap-x-2 gap-y-0.5 text-sm font-semibold text-textStrong"] do
                          "Latest result"
                          whenJust (listToMaybe fromLatest) \latest -> do
                            span_ [class_ "text-xs font-normal tabular-nums text-textWeak"] $ localTimeFmt_ "d MMM, HH:mm" latest.createdAt
                            -- Runs that found nothing publish no result, so say why the newest run is not shown here.
                            let quiet = length $ takeWhile ((> latest.createdAt) . (.startedAt)) $ filter ((== Issues.RunNoFindings) . (.status)) runs
                            when (quiet > 0) $ span_ [class_ "basis-full text-xs font-normal text-textWeak sm:basis-auto sm:before:me-2 sm:before:text-textDisabled sm:before:content-['·']"] $ toHtml $ countNoun quiet "later run" <> " had no findings"
                        IssuePage.aiChatHistoryView_ artifactLinkAttrs projectId shown
                    | otherwise -> foldMap routineEmpty_ routineM
                when (isRoutine && not (null docs)) documentsNav_
                unless (null runs) $ section_ [Aria.label_ "Routine runs"] do
                  let ownRun run = Just run.conversationId == activeConversationIdM
                      latestShown = (.id) <$> find (\r -> ownRun r && r.status == Issues.RunSucceeded) runs
                      runRow run = a_ ([href_ $ runUrl projectId run.id, class_ "grid grid-cols-[minmax(0,1fr)_auto] items-center gap-x-3 gap-y-0.5 px-3 py-2.5 hover:bg-fillHover focus-visible:outline-2 focus-visible:-outline-offset-2"] <> inspectorAttrs (urls.aiRoutineRunGet projectId run.id activeConversationIdM) <> [term "hx-select-oob" $ "#" <> runStatusId run <> ":outerHTML"]) do
                        span_ [class_ "flex min-w-0 items-baseline gap-2 text-sm text-textStrong"] do
                          span_ [class_ "shrink-0 tabular-nums"] $ localTimeFmt_ "d MMM, HH:mm" run.startedAt
                          unless (ownRun run) $ span_ [class_ "truncate text-textWeak"] $ toHtml $ fromMaybe "Run" run.title
                          -- A pull request's next push is a new attempt too; only one after a failed attempt is a retry.
                          let previous = find (\r -> r.conversationId == run.conversationId && r.attempt == run.attempt - 1) runs
                          when (run.attempt > 1) $ span_ [class_ "shrink-0 text-xs text-textWeak"] $ toHtml $ bool "retry " "run " (any ((== Issues.RunSucceeded) . (.status)) previous) <> show @Text run.attempt
                        span_ [id_ $ runStatusId run, class_ "row-span-2"] $ uncurry tonePill_ $ runStatus run.status
                        -- The newest published result is already shown in full above.
                        if isRoutine && Just run.id == latestShown then span_ [class_ "text-xs text-textWeak"] "Result shown above" else runSummary_ "" run
                      runList = div_ [class_ "divide-y divide-strokeWeak overflow-hidden rounded-lg border border-strokeWeak bg-bgRaised"] . mapM_ runRow
                  h2_ [class_ "mb-2 text-sm font-semibold text-textStrong"] "Runs"
                  showMore_ 3 (const runList) runs
            when isRoutine do
              when (null runs && isNothing routineM) $ p_ [class_ "text-sm text-textWeak"] "No runs yet. An active routine starts when the next matching event arrives."
              -- Setup, not daily reading: collapsed below the results.
              cardDisclosure_ [Aria.label_ "Routine configuration"] " space-y-5" ("Settings" >> whenJust (conversationM >>= (.routinePolicy)) (span_ [class_ "ms-auto text-xs font-normal text-textWeak"] . toHtml . policyLabel)) do
                for_ (conversationM >>= (.routinePolicy)) \policy -> do
                  let selection = case policy of Issues.ReviewSelected selected -> Just selected; (Issues.Observe; Issues.Autonomous) -> Nothing
                  if canEdit
                    then form_ [hxPost_ $ foldMap (urls.aiRoutinePolicyPost projectId) activeConversationIdM, data_ "human-confirm" "", hxSwap_ "none", class_ "group/policy space-y-2"] do
                      label_ [Lucid.for_ "routine-policy", class_ "block text-sm font-medium text-textStrong"] "Execution policy"
                      select_ [id_ "routine-policy", name_ "policy", class_ "select select-sm w-full text-base sm:text-xs"] do
                        option_ ([value_ "observe"] <> [selected_ "selected" | policy == Issues.Observe]) "Read-only"
                        option_ ([value_ "autonomous"] <> [selected_ "selected" | policy == Issues.Autonomous]) "Can make changes"
                        option_ ([value_ "review"] <> [selected_ "selected" | isJust selection]) "Review selected actions"
                      fieldset_ [class_ "hidden space-y-3 group-has-[option[value=review]:checked]/policy:block"] do
                        legend_ [class_ "text-sm font-medium text-textStrong"] "Actions requiring review"
                        for_ [minBound @Catalog.ReviewClass .. maxBound] \actionClass -> label_ [class_ "flex items-center gap-2 text-sm text-textStrong"] do
                          input_ $ [type_ "checkbox", name_ "reviewClass", value_ $ toText $ encodeEnumSC @"" actionClass, class_ "checkbox checkbox-sm"] <> [checked_ | any (elem actionClass . (.classes)) selection]
                          toHtml $ reviewClassLabel actionClass
                        label_ [class_ "block space-y-1 text-sm text-textStrong"] do
                          span_ "Required reviewer"
                          select_ [name_ "reviewApprover", class_ "select select-sm w-full text-base sm:text-xs"]
                            $ for_ @[] [Catalog.ReviewEditors, Catalog.ReviewAdministrators] \approver ->
                              option_ ([value_ $ toText $ encodeEnumSC @"Review" approver] <> [selected_ "selected" | approver == maybe Catalog.ReviewEditors (.approver) selection]) $ toHtml $ reviewerLabel approver
                        p_ [class_ "text-xs text-textWeak"] "Only checked action classes require review. Unchecked actions stay automatic. Choose at least one class."

                      p_ [class_ "text-sm text-textWeak"] "Read-only reads evidence and saves results. Can make changes also changes project resources, updates project knowledge, and publishes requested results within the authorizing member's current role, without per-action approval."
                      p_ [class_ "text-xs text-textWeak"] "Restrictions apply immediately. Greater authority applies to future runs."
                      button_ [type_ "submit", class_ "btn btn-sm btn-primary"] "Save policy"
                    else p_ [class_ "text-sm text-textWeak"] $ toHtml $ case policy of
                      (Issues.Observe; Issues.Autonomous) -> "Execution policy: " <> policyLabel policy
                      Issues.ReviewSelected selected -> "Review selected actions: " <> T.intercalate ", " (map reviewClassLabel $ toList selected.classes) <> ". Reviewers: " <> reviewerLabel selected.approver <> "."
                if canEdit
                  then form_ [hxPost_ $ foldMap (urls.aiRoutineInstructionsPost projectId) activeConversationIdM, hxSwap_ "none", class_ "space-y-2", Aria.label_ "Routine instructions"] do
                    label_ [Lucid.for_ "routine-instructions", class_ "block text-sm font-medium text-textStrong"] "Instructions"
                    textarea_ [id_ "routine-instructions", name_ "instructions", required_ "required", maxlength_ "4000", rows_ "8", class_ "textarea w-full text-base sm:text-sm"] $ toHtml $ fromMaybe "" instructions
                    p_ [class_ "text-xs text-textWeak"] "Changes apply to future runs. Past runs keep the instructions they used."
                    button_ [type_ "submit", class_ "btn btn-sm btn-primary"] "Save instructions"
                  -- A viewer reads them; an inert text box beside no Save button looked editable.
                  else section_ [Aria.label_ "Routine instructions", class_ "space-y-1"] do
                    h3_ [class_ "text-sm font-medium text-textStrong"] "Instructions"
                    p_ [class_ "whitespace-pre-wrap break-words text-sm text-textStrong"] $ toHtml $ fromMaybe "" instructions
        unless (isJust runContent && isNothing conversationM) $ form_
          [ class_ "group/composer shrink-0 border-t border-strokeWeak bg-bgBase p-4"
          , hxPost_ $ maybe (urls.aiThreadsPost projectId) (urls.aiThreadPost projectId) activeConversationIdM
          , hxTarget_ "this"
          , hxSwap_ "none"
          , hxIndicator_ "#ai-thread-input-loader"
          ]
          do
            div_ [class_ "max-w-3xl mx-auto"] $ promptField_ "ai-thread-input" (bool "Ask or delegate a task…" "Ask about these results…" isRoutine) $ [autofocus_ | not isRoutine]
            input_ [type_ "hidden", name_ "mode", value_ "chat"]
            input_ [type_ "hidden", name_ "requestId", value_ requestId.toText]
            when allowActionUi $ label_ [class_ "max-w-3xl mx-auto mt-2 max-md:hidden max-md:group-has-[textarea:not(:placeholder-shown)]/composer:flex flex cursor-pointer items-center justify-center gap-2 text-xs text-textWeak"] do
              input_ [type_ "checkbox", name_ "allowActions", value_ "true", class_ "checkbox checkbox-xs"]
              span_ "Allow the project changes I request in this message"
            p_ [class_ "max-w-3xl mx-auto mt-2 max-md:hidden max-md:group-has-[textarea:not(:placeholder-shown)]/composer:block text-xs text-textWeak text-center"] "AI can use your project data and connected integrations. Review actions before relying on them."
      aside_
        ( [ id_ "ai-inspector"
          , Aria.label_ "Conversation details"
          , class_ $ "min-w-0 border-s border-strokeWeak bg-bgRaised focus:outline-none " <> bool "hidden" "absolute inset-0 z-20 flex flex-col lg:static lg:z-auto lg:w-1/2 lg:max-w-2xl lg:shrink-0" (isJust runContent || isJust openDoc)
          ]
            -- Focus returns to the composer when details close; a routine page only takes it back for a draft, so phones keep the keyboard down.
            <> [bool [__|init if #ai-thread-input call #ai-thread-input.focus() end end|] [__|init if #ai-thread-input and #ai-thread-input.value is not '' call #ai-thread-input.focus() end end|] isRoutine | isNothing runContent && isNothing openDoc]
            <> [attribute | isJust runContent || isJust openDoc, attribute <- [term "data-open" "", tabindex_ "-1", [__|init call me.focus() end on keydown[key == 'Escape'] halt the event then send click to #ai-inspector-close end|]]]
        )
        do
          when (isJust runContent || isJust openDoc) do
            header_ [class_ "flex shrink-0 items-center justify-between gap-3 border-b border-strokeWeak px-4 py-3"] do
              span_ [class_ "text-sm font-medium text-textWeak"] $ bool "Run details" "Document" (isJust openDoc)
              case activeConversationIdM of
                Just _ ->
                  a_ ([id_ "ai-inspector-close", href_ threadHref, Aria.label_ "Close details", title_ "Close (Esc)", class_ "btn btn-sm btn-square btn-ghost text-iconNeutral transition-[color,background-color,scale] hover:bg-fillWeak hover:text-iconBrand active:scale-[0.96] max-md:min-h-11 max-md:min-w-11"] <> inspectorAttrs threadHref)
                    $ faSprite_ "xmark" "regular" "size-3.5"
                Nothing -> a_ ([id_ "ai-inspector-close", href_ $ urls.aiRoutinesGet projectId, class_ "btn btn-sm btn-ghost gap-2"] <> navTabAttrs) do
                  faSprite_ "arrow-left" "regular" "size-3.5"
                  span_ "All routines"
            div_ [class_ "min-h-0 grow overflow-y-auto px-5 py-5"] $ maybe (foldMap documentView_ openDoc) identity runContent
      where
        isRoutine = any (isJust . (.routineKind)) conversationM
        policyLabel = \case
          Issues.Observe -> "Read-only" :: Text
          Issues.Autonomous -> "Can make changes"
          Issues.ReviewSelected _ -> "Changes need review"
        reviewClassLabel = \case
          Catalog.KnowledgeChanges -> "Project knowledge"
          Catalog.ProjectChanges -> "Project resources"
          Catalog.ExternalPosts -> "External publication"
          Catalog.AdministrativeChanges -> "Administrative changes"
        reviewerLabel = \case
          Catalog.ReviewEditors -> "Editors or administrators"
          Catalog.ReviewAdministrators -> "Administrators"
        threadHref = foldMap (threadUrl projectId) activeConversationIdM
        docHref doc = foldMap (\cid -> urls.aiThreadGet projectId cid (Just doc.key)) activeConversationIdM
        (openBody, openToc) = maybe (mempty, []) (renderMarkdownTocWithPrefix $ "ai-document-" <> convId.toText <> "-") $ openDoc >>= (.content)
        inspectorAttrs href =
          [ hxGet_ href
          , hxTarget_ "#ai-inspector"
          , hxSelect_ "#ai-inspector"
          , hxSwap_ "outerHTML"
          , [__|on htmx:response:error or htmx:error
                  send errorToast(value: ['Could not load the details. Try again.']) to <body/>|]
          ]
        artifactLinkAttrs href = let url = threadHref <> href in href_ url : inspectorAttrs url
        navLink_ href = a_ ([href_ href, class_ "flex max-w-full items-center gap-2 rounded-md px-2 py-1.5 text-sm text-textWeak hover:bg-fillHover hover:text-textStrong"] <> inspectorAttrs href)

        documentsNav_ :: Html ()
        documentsNav_ = nav_ [Aria.label_ "Documents"] do
          h2_ [class_ "mb-2 text-sm font-semibold text-textStrong"] "Documents"
          showMore_
            3
            ( const $ div_ [class_ "-mx-2 grid grid-cols-1 gap-0.5"] . mapM_ \doc -> navLink_ (docHref doc) do
                faSprite_ "file-lines" "regular" "h-3.5 w-3.5 shrink-0 text-iconBrand"
                span_ [class_ "min-w-0 grow truncate"] $ toHtml doc.title
                span_ [class_ "shrink-0 text-xs tabular-nums text-textWeak"] $ localTimeFmt_ "d MMM" doc.updatedAt
            )
            docs

        documentView_ :: Issues.AIArtifact -> Html ()
        documentView_ doc =
          article_
            ( [id_ "ai-document", Aria.label_ doc.title]
                -- Routines keep appending to today's document; keep an open one current.
                <> bool [] (pollSelfAttrsWith_ "outerMorph" "ai-document" (docHref doc) "every 60s") (any ((.routineActive) . fst) routineM)
            )
            do
              h2_ [class_ "text-base font-semibold text-textStrong text-balance break-words"] $ toHtml doc.title
              p_ [class_ "mt-1 text-xs text-textWeak"] $ "Updated " >> localTimeFmt_ "MMM d, HH:mm" doc.updatedAt
              when (length openToc > 1)
                $ disclosure_ [class_ "mt-4 text-sm text-textWeak"] "" "On this page"
                $ ul_ [class_ "mt-2 space-y-1"]
                $ for_ openToc \(anchor, heading) ->
                  li_ $ a_ [href_ $ "#" <> anchor, class_ "block truncate text-textBrand hover:underline"] $ toHtml heading
              div_ [class_ "prose prose-sm mt-6 max-w-none break-words overflow-x-auto [&_h2]:scroll-mt-4"] openBody

        hasVisibleHistory :: [Issues.AIChatMessage] -> Bool
        hasVisibleHistory = any ((`elem` [Issues.ChatAssistant, Issues.ChatExecutionEvent]) . (.role))

        routineOverview_ :: Issues.ConversationSummary -> Html ()
        routineOverview_ conversation = section_ [class_ "space-y-3", Aria.label_ "Routine status"] do
          div_ [class_ "flex items-start justify-between gap-3"] do
            routineFacts_ conversation
            when (canEdit && isJust conversation.routineInterval) $ div_ [class_ "flex shrink-0 items-center gap-1"] do
              let button url label primary = form_ [hxPost_ url, hxSwap_ "none", term "hx-disable" "find button"] $ button_ [type_ "submit", class_ $ "btn btn-xs active:scale-[0.96] transition-transform " <> bool "btn-outline" "btn-primary" primary] label
              if conversation.routineActive
                then do
                  unless (isJust conversation.routineRunningSince) $ button (urls.aiRoutineResumePost projectId conversation.conversationId True) (faSprite_ "play" "solid" "h-3 w-3" >> "Run now") True
                  button (urls.aiRoutinePausePost projectId conversation.conversationId) "Pause" False
                else button (urls.aiRoutineResumePost projectId conversation.conversationId False) "Resume" True
          -- An unedited catalog routine reads as its one-line ask; the full prompt stays under Settings.
          let template = Issues.routineTemplate =<< conversation.templateKey
          whenJust (maybe instructions (\t -> if instructions == Just t.prompt then Just t.ask else instructions) template) $ blockquote_ [class_ "line-clamp-2 border-s-2 border-strokeWeak ps-3 text-sm text-textWeak text-pretty"] . toHtml

        routineFacts_ :: Issues.ConversationSummary -> Html ()
        routineFacts_ conversation =
          div_ [class_ "flex min-w-0 flex-wrap items-center gap-x-3 gap-y-1 text-sm text-textWeak sm:gap-x-2 sm:[&>*+*]:before:me-2 sm:[&>*+*]:before:text-textDisabled sm:[&>*+*]:before:content-['·']"] do
            span_ $ uncurry tonePill_ $ routineStatus conversation
            -- Editors see the cadence on the header's schedule control (labelled from md up).
            span_ [class_ "md:hidden" | canEdit && isJust conversation.routineInterval] $ toHtml $ routineSchedule conversation
            span_ [class_ "tabular-nums"] case (conversation.routineRunningSince, conversation.routineLastRunAt, conversation.routineLastRunStatus) of
              -- The same field as the "Running now" pill, so the two never disagree.
              (Just since, _, _) -> span_ [class_ "whitespace-nowrap"] $ "Started " >> localTimeFmt_ "d MMM, HH:mm" since
              (Nothing, Just at, Just status) -> span_ [class_ "inline-flex items-center gap-2 whitespace-nowrap"] $ "Last run " >> localTimeFmt_ "d MMM, HH:mm" at >> uncurry toneDot_ (runStatus status)
              _ -> "Not run yet"
            failedRuns_ runs
            whenJust (conversation.routineNextRunAt <* guard conversation.routineActive) $ span_ [class_ "tabular-nums"] . ("Next run " >>) . localTimeFmt_ "d MMM, HH:mm"
            whenJust (mfilter (/= Issues.DestinationConversation) conversation.routineDestination) $ span_ . toHtml . destinationLabel

        reportView_ :: AI.ReportDigest -> Html ()
        reportView_ digest = section_ [Aria.label_ "Latest report", class_ "space-y-6"] do
          div_ do
            h2_ [class_ "mb-1 text-xs font-medium text-textWeak"] "Latest report"
            p_ [class_ "text-lg font-semibold text-textStrong text-pretty"] $ toHtml digest.headline
          forM_ (zip [0 :: Int ..] digest.highlights) \(i, h) -> article_ [class_ "space-y-2 border-t border-strokeWeak pt-5"] do
            h3_ [class_ "text-sm font-semibold text-textStrong"] $ toHtml h.title
            unless (T.null h.detail) $ p_ [class_ "text-sm text-textStrong text-pretty"] $ toHtml h.detail
            whenJust h.widget \w -> IssuePage.aiChatWidgets_ projectId ("ai-report-" <> show i <> "-") [w] Nothing
            whenJust h.link \l -> a_ [href_ l, class_ "inline-flex items-center gap-1 text-sm text-textBrand hover:underline"] $ "Explore" >> faSprite_ "arrow-right" "regular" "h-3 w-3 rtl:-scale-x-100"

        routineEmpty_ :: (Issues.ConversationSummary, Issues.RoutineInterval) -> Html ()
        routineEmpty_ (conversation, _) =
          emptyState_ def{icon = Just "clock"} "No completed run yet"
            $ if conversation.routineActive
              then "This routine is scheduled. Its first result will appear here after the next run."
              else "This routine is paused. Resume its schedule to produce a new result."


routineInstallPostH :: Projects.ProjectId -> RoutineTemplateForm -> ATAuthCtx (ActionResult UnknownTemplate AIPage)
routineInstallPostH pid form = act do
  (_, project, _) <- mkAIPageCtx pid
  (sess, _) <- requireRoutineEdit pid
  forM (maybeToRight UnknownTemplate $ Issues.routineTemplate form.templateKey) \template ->
    ThreadPage pid <$> do
      Issues.ensureRoutineTemplate sess.user.id pid project.timeZone template >>= \case
        Left convId -> convId <$ authorizeConversation pid convId
        Right (convId, scheduled) -> convId <$ enqueue (pure scheduled)


startThreadPostHWithTools :: Maybe AI.ProjectTools -> Projects.ProjectId -> AIChatForm -> ATAuthCtx (ActionResult NewThreadError AIPage)
startThreadPostHWithTools projectTools pid form = act do
  authorizeProject pid
  forM newThread \request -> do
    origin <- case request of
      NewChat _ -> pure Issues.WebConversation
      NewRoutine _ interval -> Issues.WebRoutine interval <$ requireRoutineEdit pid
    requestId <- maybe (UUIDId <$> UUID.genUUID) pure form.requestId
    let convId = requestConversation requestId
    ThreadPage pid convId <$ submitTurn projectTools origin requestId (form.allowActions == Just True) QueuedTurn pid convId (case request of NewChat p -> p; NewRoutine p _ -> p)
  where
    newThread = do
      prompt <- first NewThreadPrompt $ normalizeQuery form.query
      case (form.mode, form.intervalMinutes) of
        (ModeChat, Nothing) -> Right $ NewChat prompt
        (ModeChat, Just _) -> Left ChatWithInterval
        (ModeRoutine, Nothing) -> Left RoutineWithoutInterval
        (ModeRoutine, Just interval) -> Right $ NewRoutine prompt interval


threadPostHWithTools :: Maybe AI.ProjectTools -> Projects.ProjectId -> UUIDId "conversation" -> AIChatForm -> ATAuthCtx (ActionResult TurnError AIPage)
threadPostHWithTools projectTools pid convId form = act do
  authorizeConversation pid convId
  authorizeProject pid
  case normalizeQuery form.query of
    Left err -> pure $ Left $ TurnPrompt err
    Right prompt ->
      do
        requestId <- maybe (UUIDId <$> UUID.genUUID) pure form.requestId
        Issues.getConversation pid convId >>= traverse \conversation -> do
          case Issues.conversationIssueId conversation of
            Just issueId -> void $ IssuePage.aiChatPostHWithTools projectTools pid issueId (IssuePage.AIChatForm prompt $ Just requestId)
            Nothing -> submitTurn projectTools Issues.WebMessage requestId (form.allowActions == Just True) QueuedTurn pid convId prompt
          pure $ ThreadPage pid convId
        <&> maybeToRight ConversationGone


threadTitlePostH :: Projects.ProjectId -> UUIDId "conversation" -> TitleForm -> ATAuthCtx (ActionResult EmptyTitle AIPage)
threadTitlePostH pid convId form = act do
  void $ authorizeThread pid convId
  let title = T.strip form.conversationTitle
  if T.null title
    then pure $ Left EmptyTitle
    else Right (ThreadPage pid convId) <$ Issues.renameConversation pid convId title


threadDeleteH :: Projects.ProjectId -> UUIDId "conversation" -> ATAuthCtx (RespHeaders (Done AIPage))
threadDeleteH pid convId = do
  whenM (authorizeThread pid convId) $ void $ routineDeleteH pid convId
  Issues.deleteConversation pid convId >> done (ThreadsPage pid)


-- | Members manage their chats; a conversation carrying a routine only as that routine (Editor and up),
-- since deleting the conversation cascades to the routine. True when it carries one.
authorizeThread :: Projects.ProjectId -> UUIDId "conversation" -> ATAuthCtx Bool
authorizeThread pid convId = do
  authorizeConversation pid convId >> authorizeProject pid
  routine <- any (isJust . (.routineKind)) <$> Issues.getConversation pid convId
  routine <$ when routine (void $ ProjectMembers.sessionAndProjectAtLeast ProjectMembers.PEdit pid)


-- | A new conversation's id derives from its first request, so a resubmitted request finds it again.
requestConversation :: UUIDId "ai_routine_run" -> UUIDId "conversation"
requestConversation requestId = UUIDId $ UUID5.generateNamed requestId.unUUIDId $ BS.unpack "web-conversation"


-- | Runs a queued conversation request on this server's own background stack.
type RunNow = Projects.ProjectId -> UUIDId "ai_routine_run" -> IO ()


-- | Each inline run holds a pooled connection for its whole run, so a member's third concurrent
-- run takes the bounded job queue instead (pulling its deferred fallback forward).
resumeNow :: RunNow -> Projects.UserId -> Projects.ProjectId -> UUIDId "ai_routine_run" -> ATAuthCtx ()
resumeNow runNow user pid run = do
  appCtx <- ask @AuthContext
  ifM
    ((<= 2) <$> Issues.runningConversationRuns user)
    (forkBackgroundFor (20 * 60 * 1_000_000) appCtx.backgroundScope "Dock request" $ liftIO $ runNow pid run)
    (Jobs.scheduleJob Jobs.WakeNow $ Jobs.RunConversation pid run)


-- | Where a member's turn runs: the shared job queue, or (from the dock) this server right away,
-- with the queued job deferred as the fallback should this process die mid-run.
data TurnRunner = QueuedTurn | DockTurn Issues.PageContext RunNow


submitTurn :: Maybe AI.ProjectTools -> Issues.InteractiveOrigin -> UUIDId "ai_routine_run" -> Bool -> TurnRunner -> Projects.ProjectId -> UUIDId "conversation" -> Text -> ATAuthCtx ()
submitTurn projectTools origin requestId allowActions runner pid convId prompt = do
  appCtx <- ask @AuthContext
  (sess, _) <- Projects.sessionAndProject pid
  -- The shared demo guest is anyone on the internet: its turns may read, never act.
  let policy = if allowActions && not (Projects.isDemoGuest sess.user) then Issues.Autonomous else Issues.Observe
  retained <- Issues.getRoutineRun pid requestId
  member <- ProjectMembers.getUserPermission pid sess.user.id
  let browserOnly = case (.source) <$> retained of
        Just Issues.InteractiveRun{} -> True
        (Nothing; Just Issues.ScheduledRun; Just Issues.TriggeredRun{}; Just Issues.ConversationRun{}; Just Issues.FixRun{}) -> isNothing member
  now <- Time.currentTime
  let (pageContext, timing) = case runner of
        QueuedTurn -> (Nothing, Jobs.WakeNow)
        DockTurn page _ -> (Just page, Jobs.DeferUntil $ addUTCTime 600 now)
      admit = if browserOnly then Issues.startInteractiveRun else Jobs.startConversation timing
  admit pageContext pid convId sess.user.id requestId prompt policy origin >>= \case
    Issues.ConflictingRequest -> throwError Servant.err409{Servant.errBody = "Request ID already belongs to another request"}
    Issues.AcceptedRequest scheduled -> when browserOnly $ for_ scheduled $ \routine -> BackgroundJobs.enqueueAIRoutine appCtx routine.id routine.scheduledAt
  case runner of
    DockTurn _ runNow | not browserOnly -> resumeNow runNow sess.user.id pid requestId
    (QueuedTurn; DockTurn{}) -> pass
  when browserOnly do
    mode <- fmap AI.DurableRun $ AI.requireRunContext pid $ Issues.InteractiveClaim sess.user.id convId requestId
    result <- Bots.processAIQueryWithMode (Just appCtx.config) projectTools mode (AI.MemberAccess AI.WebSession sess.user.id) pid prompt (Just convId) appCtx.config.openaiModel appCtx.config.openaiApiKey
    case result of
      Left err -> throwError Servant.err502{Servant.errBody = encodeUtf8 err}
      Right _ -> pass


-- | The composer's prompt: it grows with its text, Enter sends it, and the send button spins while
-- the form (whose @hx-indicator@ names @<id>-loader@) is in flight.
promptField_ :: Text -> Text -> [Attribute] -> Html ()
promptField_ inputId placeholder attrs = div_ [class_ "flex items-end gap-2 rounded-xl bg-bgRaised p-2 shadow-[0_0_0_1px_var(--color-strokeWeak),0_4px_12px_oklch(0_0_0/0.05)] focus-within:shadow-[0_0_0_2px_var(--color-strokeFocus)]"] do
  textarea_
    ( [ name_ "query"
      , id_ inputId
      , rows_ "1"
      , maxlength_ "4000"
      , required_ "required"
      , placeholder_ placeholder
      , Aria.label_ "Message Monoscope AI"
      , class_ "min-h-9 max-h-40 grow resize-none border-0 bg-transparent px-2 py-2 text-base leading-6 [field-sizing:content] placeholder:text-textWeak focus:outline-none sm:text-sm sm:leading-5"
      , [__|on keydown[key=='Enter' and not shiftKey] halt the event then call my form.requestSubmit() end|]
      ]
        <> attrs
    )
    ""
  button_ [type_ "submit", Aria.label_ "Send message", class_ "group/send flex size-9 shrink-0 cursor-pointer items-center justify-center rounded-lg bg-fillBrand-strong text-white transition-transform active:scale-[0.96]"] do
    span_ [id_ $ inputId <> "-loader", class_ "htmx-indicator"] $ faSprite_ "spinner" "regular" "size-3.5 animate-spin"
    span_ [class_ "inline-flex group-has-[.htmx-request]/send:hidden"] $ faSprite_ "arrow-up" "regular" "size-3.5"


normalizeQuery :: Text -> Either PromptError Text
normalizeQuery = (\prompt -> if T.null prompt then Left EmptyPrompt else if T.length prompt > 4000 then Left PromptTooLong else Right prompt) . T.strip


authorizeProject :: Projects.ProjectId -> ATAuthCtx ()
authorizeProject pid = do
  (sess, _) <- Projects.sessionAndProject pid
  unlessM (isJust <$> ProjectMembers.getSessionPermission pid sess.user.id) $ throwError Servant.err403


-- | Schedule the routine's next run, if the write produced one.
enqueue :: ATAuthCtx (Maybe Issues.ScheduledRoutine) -> ATAuthCtx ()
enqueue write = do
  appCtx <- ask @AuthContext
  whenJustM write \routine -> BackgroundJobs.enqueueAIRoutine appCtx routine.id routine.scheduledAt


routinePostH :: Projects.ProjectId -> UUIDId "conversation" -> RoutineForm -> ATAuthCtx (RespHeaders (Done AIPage))
routinePostH pid convId form = do
  authorizeConversation pid convId
  (sess, _) <- requireRoutineEdit pid
  whenJustM (Issues.getConversation pid convId) \conversation ->
    when (conversation.conversationType == Issues.CTWeb) do
      enqueue (Issues.upsertRoutine sess.user.id pid convId form.intervalMinutes)
      Projects.logAudit pid Projects.AERoutineSaved sess (Just $ Projects.AuditTarget Projects.ATRoutine convId.toText conversation.title) Nothing
  done $ ThreadPage pid convId


routinePausePostH :: Projects.ProjectId -> UUIDId "conversation" -> ATAuthCtx (RespHeaders (Done AIPage))
routinePausePostH pid convId = authorizeConversation pid convId >> void (requireRoutineEdit pid) >> Issues.pauseRoutine pid convId >> Jobs.wakeStoppedReviews (Issues.StopRoutine pid convId) >> done (ThreadPage pid convId)


routineCancelPostH, routineDeleteH :: Projects.ProjectId -> UUIDId "conversation" -> ATAuthCtx (RespHeaders (Done AIPage))
routineCancelPostH pid convId = authorizeConversation pid convId >> void (requireRoutineEdit pid) >> Issues.cancelRoutineRun pid convId >> Jobs.wakeStoppedReviews (Issues.StopRoutine pid convId) >> done (RoutinesPage pid)


-- | Resume a paused routine on its schedule, or (@now@) start an active one immediately.
routineResumePostH :: Projects.ProjectId -> UUIDId "conversation" -> Bool -> ATAuthCtx (RespHeaders (Done AIPage))
routineResumePostH pid convId now = do
  authorizeConversation pid convId
  (sess, _) <- requireRoutineEdit pid
  enqueue (Issues.resumeRoutine (bool Issues.ResumeSchedule Issues.RunNow now) sess.user.id pid convId)
  done $ ThreadPage pid convId


routineDeleteH pid convId = do
  authorizeConversation pid convId
  (sess, _) <- requireRoutineEdit pid
  titleM <- fmap (.title) <$> Issues.getConversation pid convId
  Issues.pauseRoutine pid convId >> Jobs.wakeStoppedReviews (Issues.StopRoutine pid convId) >> Issues.deleteRoutine pid convId
  Projects.logAudit pid Projects.AERoutineDeleted sess (Projects.AuditTarget Projects.ATRoutine convId.toText <$> titleM) Nothing
  done (RoutinesPage pid)


routineDestinationPostH :: Projects.ProjectId -> UUIDId "conversation" -> RoutineDestinationForm -> ATAuthCtx (ActionResult EmailOnlyForReports AIPage)
routineDestinationPostH pid convId form = act do
  authorizeConversation pid convId
  void (requireRoutineEdit pid)
  applied <- Issues.setRoutineDestination pid convId form.destination
  pure $ if not applied && form.destination == Issues.DestinationEmail then Left EmailOnlyForReports else Right (RoutinesPage pid)


routinePolicyPostH :: Projects.ProjectId -> UUIDId "conversation" -> RoutinePolicyForm -> ATAuthCtx (ActionResult NoReviewClasses PolicySaved)
routinePolicyPostH pid conversation form = act do
  authorizeConversation pid conversation
  (session, _) <- requireRoutineEdit pid
  case form of
    MissingReviewClasses -> pure $ Left NoReviewClasses
    RoutinePolicyForm policy -> Right PolicySaved <$ Issues.setRoutinePolicy session.user.id pid conversation policy


data PolicySaved = PolicySaved
  deriving stock (Eq, Generic, Show)
  deriving (Outcome) via Says "Execution policy saved." PolicySaved


operationGetH :: Projects.ProjectId -> UUIDId "agent_operation" -> ATAuthCtx (RespHeaders (PageCtx (Html ())))
operationGetH pid identifier = do
  run <- Investigations.getOperationRun pid identifier >>= maybe (throwError Servant.err404) pure
  routineRunGetH pid run Nothing


-- | The operation page re-rendered after a review decision; 'ReviewUnavailable' never reaches it (403).
data OperationReviewed = OperationReviewed {response :: Investigations.ReviewResponse, page :: Html ()}


instance ToHtml OperationReviewed where
  toHtml = toHtml . (.page)
  toHtmlRaw = toHtml


instance Outcome OperationReviewed where
  outcomeBody = toHtml
  outcomeToast r = case r.response of
    Investigations.ReviewSaved{} -> Just "Decision saved."
    Investigations.ReviewAlreadyDecided{} -> Just "This action already has a decision."
    Investigations.ReviewExpired; Investigations.ReviewUnavailable -> Nothing


operationReviewPostH :: Projects.ProjectId -> UUIDId "agent_operation" -> OperationReviewForm -> ATAuthCtx (RespHeaders (Done OperationReviewed))
operationReviewPostH pid identifier form = do
  (session, _) <- requireRoutineEdit pid
  response <- Jobs.reviewOperation pid session.user.id identifier form.decision
  when (response == Investigations.ReviewUnavailable) $ throwError Servant.err403
  when (response == Investigations.ReviewExpired) $ addErrorToast "This action's review deadline has passed." Nothing
  done . OperationReviewed response . (.content) . Servant.getResponse =<< operationGetH pid identifier


-- | The last run is one sample: a routine that keeps failing between passes (per PR, per issue) must not read healthy.
failedRuns_ :: [Issues.RoutineRun] -> Html ()
failedRuns_ runs =
  let failed = length $ filter (Issues.runFailed . (.status)) runs
   in when (failed > 0) $ span_ [class_ "text-textError"] $ toHtml $ fmtInt failed <> " of the last " <> fmtInt (length runs) <> " runs failed"


-- | A list that shows its first @n@ (or all of @n + 1@, rather than hide a single one) and folds the rest
-- under "Show N more". The renderer learns whether it draws the folded part.
showMore_ :: Int -> (Bool -> [a] -> Html ()) -> [a] -> Html ()
showMore_ n render xs = do
  let (shown, more) = splitAt (bool n (n + 1) (length xs == n + 1)) xs
  render False shown
  unless (null more) $ details_ [class_ "group/more mt-1", term "hx-morph-skip" ""] do
    summary_ [class_ "cursor-pointer list-none rounded-md px-1 py-1 text-xs font-medium text-textBrand hover:underline [&::-webkit-details-marker]:hidden"] do
      span_ [class_ "group-open/more:hidden"] $ toHtml $ "Show " <> fmtInt (length more) <> " more"
      span_ [class_ "hidden group-open/more:inline"] "Show fewer"
    div_ [class_ "mt-1"] $ render True more


routineStatus :: Issues.ConversationSummary -> (BadgeColor, Text)
routineStatus conversation
  | isJust conversation.routineRunningSince = (BrandBadge, "Running now")
  | conversation.routineActive = (SuccessBadge, "Active")
  | otherwise = (NeutralBadge, "Paused")


routineSchedule :: Issues.ConversationSummary -> Text
routineSchedule r = maybe (foldMap Issues.routineKindLabel r.routineKind) Issues.routineCadence r.routineInterval


-- | A run's one-line outcome: its error, else the opening of its result. The status pill beside it carries the colour.
runSummary_ :: Text -> Issues.RoutineRun -> Html ()
runSummary_ extra run = whenJust (run.error <|> (summaryLine =<< run.summary)) \line ->
  span_ [class_ $ "block truncate text-xs text-textWeak " <> extra, title_ line] $ toHtml line


destinationLabel :: Issues.RoutineDestination -> Text
destinationLabel = \case
  Issues.DestinationConversation -> "In app only"
  Issues.DestinationEmail -> "Email and team chat"
  Issues.DestinationSlack -> "Post to Slack"


-- | First prose line of a markdown result, for one-line history rows.
--
-- >>> summaryLine "## Weekly report\n\n- **3 new issues** since Monday"
-- Just "Weekly report"
-- >>> summaryLine "- **3 new issues** since Monday"
-- Just "3 new issues since Monday"
-- >>> summaryLine "\n  \n"
-- Nothing
summaryLine :: Text -> Maybe Text
summaryLine = find (not . T.null) . map (T.strip . T.replace "**" "" . T.dropWhile (`elem` ("#*->| " :: String))) . lines


runStatus :: Issues.RoutineRunStatus -> (BadgeColor, Text)
runStatus = \case
  Issues.RunRunning -> (BrandBadge, "Running")
  Issues.RunSucceeded -> (SuccessBadge, "Succeeded")
  Issues.RunNoFindings -> (NeutralBadge, "No findings")
  Issues.RunFailed -> (ErrorBadge, "Failed")
  Issues.RunTimedOut -> (WarningBadge, "Timed out")
  Issues.RunCancelled -> (NeutralBadge, "Cancelled")


routineRunGetH :: Projects.ProjectId -> UUIDId "ai_routine_run" -> Maybe (UUIDId "conversation") -> ATAuthCtx (RespHeaders (PageCtx (Html ())))
routineRunGetH pid runId originM = do
  run <- Issues.getRoutineRun pid runId >>= maybe (throwError Servant.err404) pure
  threadPageGetH pid (fromMaybe run.conversationId originM) Nothing (Just run) Nothing


routineInstructionsPostH :: Projects.ProjectId -> UUIDId "conversation" -> RoutineInstructionsForm -> ATAuthCtx (ActionResult PromptError AIPage)
routineInstructionsPostH pid convId form = act do
  authorizeConversation pid convId
  (sess, _) <- requireRoutineEdit pid
  forM (normalizeQuery form.instructions) \instructions -> ThreadPage pid convId <$ Issues.setRoutineInstructions sess.user.id pid convId instructions


-- | Routines and action reviews act through the project's accounts, so never for the shared demo guest.
requireRoutineEdit :: Projects.ProjectId -> ATAuthCtx (Projects.Session, Projects.Project)
requireRoutineEdit = ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit


canEditRoutines :: Projects.ProjectId -> ATAuthCtx Bool
canEditRoutines pid = do
  (sess, _) <- Projects.sessionAndProject pid
  if Projects.isDemoGuest sess.user then pure False else maybe False (>= ProjectMembers.PEdit) <$> ProjectMembers.getUserPermission pid sess.user.id


currentViewerPermission :: Projects.ProjectId -> ATAuthCtx ProjectMembers.Permissions
currentViewerPermission pid = do
  (session, _) <- Projects.sessionAndProject pid
  fromMaybe ProjectMembers.PView <$> ProjectMembers.getSessionPermission pid session.user.id


visibleConversations :: Projects.ProjectId -> ATAuthCtx [Issues.ConversationSummary]
visibleConversations pid = do
  (session, _) <- Projects.sessionAndProject pid
  role <- currentViewerPermission pid
  Issues.listVisibleConversations pid role (Investigations.MemberViewer session.user.id)


authorizeConversation :: Projects.ProjectId -> UUIDId "conversation" -> ATAuthCtx ()
authorizeConversation pid conversation = do
  (session, _) <- Projects.sessionAndProject pid
  unlessM (AI.canReadEvidence (AI.MemberAccess AI.WebSession session.user.id) pid conversation) $ throwError Servant.err403


threadUrl :: Projects.ProjectId -> UUIDId "conversation" -> Text
threadUrl pid conv = urls.aiThreadGet pid conv Nothing


runUrl :: Projects.ProjectId -> UUIDId "ai_routine_run" -> Text
runUrl pid run = urls.aiRoutineRunGet pid run Nothing


data CopilotForm = CopilotForm
  { query :: Text
  , conversation :: Maybe (UUIDId "conversation")
  , allowActions :: Maybe Bool
  , requestId :: Maybe (UUIDId "ai_routine_run")
  , path :: Text
  , title :: Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


-- | The floating assistant on every project page: recent sessions as bubbles, the selected one's
-- transcript and composer, and the page change its newest tool calls ask the browser for.
data CopilotDock = CopilotDock
  { projectId :: Projects.ProjectId
  , requestId :: UUIDId "ai_routine_run"
  , sessions :: [Issues.CopilotSession]
  , selected :: Maybe OpenSession
  , pageChange :: Maybe PageChange
  }


-- | Another page arrives by the usual morphing navigation; the current one is swapped whole, since
-- morphing a page onto itself keeps stale widget state (a dashboard's grid rendered empty).
data PageChange = Visit Text | Reload Text


-- | @answer@ is the finished reply, which counts as one step after the tool calls.
data OpenSession = OpenSession {session :: Issues.CopilotSession, messages :: [Issues.AIChatMessage], calls :: [AI.ToolCallInfo], answer :: Maybe Text, browserCall :: Maybe (Int64, LLM.ToolCall)}


instance Outcome CopilotDock where
  outcomeBody = toHtml


data BrowserAnswer = BrowserAnswer {call :: Text, result :: Text}
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


-- | Only the requester can answer the captured checkpoint; repeated or stale answers change nothing.
copilotBrowserPostH :: RunNow -> Projects.ProjectId -> UUIDId "ai_routine_run" -> Int64 -> BrowserAnswer -> ATAuthCtx (RespHeaders Servant.NoContent)
copilotBrowserPostH runNow pid runId revision answer = do
  (sess, _) <- Projects.sessionAndProject pid
  run <- Issues.getRoutineRun pid runId >>= maybe (throwError Servant.err404) pure
  whenM (Investigations.answerBrowserCall (Investigations.RunTurn pid run.conversationId sess.user.id runId) revision answer.call (T.take 20000 answer.result)) $ resumeNow runNow sess.user.id pid runId
  addRespHeaders Servant.NoContent


-- | Dismissing keeps whichever other conversation the dock had open; pinning one back opens it.
copilotVisibilityPostH :: Projects.ProjectId -> UUIDId "conversation" -> Issues.DockVisibility -> Maybe (UUIDId "conversation") -> ATAuthCtx (RespHeaders CopilotDock)
copilotVisibilityPostH pid convId visibility selected = do
  (sess, _) <- Projects.sessionAndProject pid
  Issues.setCopilotVisibility pid sess.user.id convId visibility
  addRespHeaders =<< copilotDock pid (case visibility of Issues.DockShown -> Just convId; Issues.DockDismissed -> mfilter (/= convId) selected) Nothing Nothing


-- | @seen@ counts the selected run's tool calls the page already acted on; without it nothing replays.
copilotDockGetH :: Projects.ProjectId -> Maybe (UUIDId "conversation") -> Maybe Int -> Maybe Text -> ATAuthCtx (RespHeaders CopilotDock)
copilotDockGetH pid convM seen = addRespHeaders <=< copilotDock pid convM seen


copilotPostH :: Maybe AI.ProjectTools -> RunNow -> Projects.ProjectId -> CopilotForm -> ATAuthCtx (ActionResult TurnError CopilotDock)
copilotPostH projectTools runNow pid form = act do
  authorizeProject pid
  forM (first TurnPrompt $ normalizeQuery form.query) \prompt -> do
    requestId <- maybe (UUIDId <$> UUID.genUUID) pure form.requestId
    (convId, origin) <- case form.conversation of
      Just convId -> (convId, Issues.WebMessage) <$ authorizeConversation pid convId
      Nothing -> pure (requestConversation requestId, Issues.WebConversation)
    submitTurn projectTools origin requestId (form.allowActions == Just True) (DockTurn (Issues.PageContext form.path form.title) runNow) pid convId prompt
    copilotDock pid (Just convId) (Just 0) Nothing


copilotDock :: Projects.ProjectId -> Maybe (UUIDId "conversation") -> Maybe Int -> Maybe Text -> ATAuthCtx CopilotDock
copilotDock pid convM seen currentUrl = do
  (sess, _) <- Projects.sessionAndProject pid
  requestId <- UUIDId <$> UUID.genUUID
  sessions <- Issues.copilotSessions pid sess.user.id
  selected <- forM (convM >>= \convId -> find ((== convId) . (.conversationId)) sessions) \session -> do
    (messages, checkpoint) <- concurrently (Issues.selectChatHistory pid session.conversationId) (Investigations.loadCheckpointFor $ Investigations.RunCheckpoint $ Investigations.RunTurn pid session.conversationId sess.user.id session.runId)
    let saved = (.checkpoint) <$> checkpoint
    pure $ OpenSession session messages (foldMap Investigations.checkpointToolCalls saved) ((.response) <$> (Investigations.checkpointAnswer =<< saved)) (Investigations.checkpointBrowserCall =<< checkpoint)
  let fresh = foldMap (\open -> foldMap (`drop` open.calls) seen) selected
      wrote = any (\call -> any Catalog.requiresAutonomy (join $ Map.lookup call.name Catalog.policiesByName)) fresh
      -- An answer in the explorer's own reply shape (a log view) is shown there, unless the run opened a page itself.
      answered = do
        open <- selected
        guard $ any (<= length open.calls) seen && not (any (isJust . openedPath) open.calls)
        reply <- rightToMaybe . AI.parseLLMResponse =<< open.answer
        logExplorerUrl pid <> "?query=" <> toUriStr (foldMap AI.modelQueryText reply.query) <> foldMap TimePicker.rangeQuery reply.timeRange <$ guard (reply.visualization == Just "logs")
      current = snd . T.breakOn "/p/" <$> currentUrl
      visit page = bool Visit Reload (Just page == current) page
  pure CopilotDock{projectId = pid, requestId, sessions, selected, pageChange = visit <$> (viaNonEmpty last (mapMaybe (AI.projectPagePath pid <=< openedPath) fresh) <|> answered) <|> (Reload <$> current <* guard wrote)}


openedPath :: AI.ToolCallInfo -> Maybe Text
openedPath call = case Map.lookup "path" call.args of
  Just (AE.String path) | call.name == Catalog.localToolName Catalog.OpenPage -> Just path
  _ -> Nothing


instance ToHtml CopilotDock where
  toHtmlRaw = toHtml
  toHtml = toHtml . copilotDock_


copilotDock_ :: CopilotDock -> Html ()
copilotDock_ dock =
  div_
    ( [id_ "ai-dock", class_ "group/dock pointer-events-none fixed inset-x-0 bottom-3 z-[60] flex flex-col items-center gap-2 px-3"]
        <> [attribute | any ((== Issues.RunRunning) . (.status)) dock.sessions, attribute <- [hxGet_ $ urls.aiDockGet dock.projectId selectedId (Just seen), hxTrigger_ $ if isJust pending then "every 1s" else "every 2s", hxSwap_ "outerMorph"]]
    )
    do
      uiToggle_ [id_ "ai-dock-open", class_ "hidden", term "hx-morph-skip" "", Aria.hidden_ "true"]
      for_ dock.selected panel_
      unless (null dock.sessions) $ div_ [class_ "pointer-events-auto flex max-w-full items-center gap-0.5 overflow-x-auto rounded-full border border-strokeWeak bg-bgRaised p-1 shadow-[0_8px_24px_-8px_oklch(0_0_0/0.3)]"] do
        button_ [type_ "button", class_ "flex shrink-0 cursor-pointer items-center gap-1.5 rounded-full px-2.5 py-1.5 text-xs text-textWeak transition-[scale,background-color] hover:bg-fillHover active:scale-[0.97]", title_ "New request (⌘K)", [__|on click send paletteToggle to #cmd-palette-global|]] do
          faSprite_ "sparkles" "regular" "size-3.5 text-iconBrand"
          span_ [class_ "max-sm:sr-only"] "Ask AI"
          kbd_ [class_ "font-sans text-textDisabled max-sm:hidden"] "⌘K"
        for_ (take 6 $ filter (not . (.dismissed)) dock.sessions) bubble_
        -- Dismissed sessions wait here until pinned back.
        whenNotNull (filter (.dismissed) dock.sessions) \dismissed -> do
          button_ ([type_ "button", class_ "flex shrink-0 cursor-pointer items-center gap-1 rounded-full px-2.5 py-1.5 text-xs text-textWeak transition-[scale,background-color] hover:bg-fillHover active:scale-[0.97]", title_ "Dismissed conversations"] <> popoverTrigger_ "ai-dock-dismissed") do
            faSprite_ "clock" "regular" "size-3"
            toHtml $ fmtInt (length dismissed)
          ul_ ([class_ "dropdown dropdown-top dropdown-end menu menu-sm mb-2 w-72 rounded-box border border-strokeWeak bg-bgRaised p-1 shadow-lg", Aria.label_ "Dismissed conversations"] <> popoverPanel_ "ai-dock-dismissed")
            $ for_ dismissed \session -> li_ $ button_ [type_ "button", class_ "flex items-center gap-2", title_ "Pin back to the island", hxPost_ $ urls.aiDockVisibilityPost pid session.conversationId Issues.DockShown selectedId, hxTarget_ "#ai-dock", hxSwap_ "outerMorph"] do
              statusIcon_ session.status
              span_ [class_ "min-w-0 flex-1 truncate"] $ toHtml session.title
              faSprite_ "thumbtack" "regular" "size-3 text-iconNeutral"
      -- The tab executes a paused browser call once (morph keeps the element) and posts its answer.
      for_ ((,) <$> dock.selected <*> pending) \(open, (revision, call)) ->
        term "ai-browser-call" [id_ $ "ai-browser-call-" <> open.session.runId.toText <> "-" <> show revision, data_ "tool" $ LLM.toolFunctionName $ LLM.toolCallFunction call, data_ "args" $ encodeText $ LLM.toolFunctionArguments $ LLM.toolCallFunction call, data_ "call" $ LLM.toolCallId call, data_ "answer" $ urls.aiDockBrowserPost pid open.session.runId revision] ""
      whenJust dock.pageChange \case
        -- The child clicks it: navTabAttrs already owns the anchor's hyperscript attribute.
        Visit href -> a_ ([href_ href, class_ "hidden"] <> navTabAttrs) $ span_ [[__|init call my parentElement.click()|]] ""
        Reload href -> div_ [class_ "hidden", hxGet_ href, hxTrigger_ "load", hxTarget_ "#main-content", hxSelect_ "#main-content", hxSwap_ "outerHTML"] ""
  where
    selectedId = (.session.conversationId) <$> dock.selected
    seen = maybe 0 (\open -> length open.calls + length open.answer) dock.selected
    pending = (.browserCall) =<< dock.selected
    pid = dock.projectId

    bubble_ :: Issues.CopilotSession -> Html ()
    bubble_ session = do
      let content = statusIcon_ session.status >> span_ [class_ "max-w-40 truncate"] (toHtml session.title)
          selected = Just session.conversationId == selectedId
      div_ [class_ $ "group/bubble flex shrink-0 items-center rounded-full text-xs transition-[opacity,scale,background-color] duration-200 ease-(--ease-out-quint) hover:bg-fillHover starting:scale-95 starting:opacity-0 " <> bool "text-textWeak" "bg-fillWeak font-medium text-textStrong" selected] do
        if selected
          then label_ [Lucid.for_ "ai-dock-open", class_ "flex cursor-pointer items-center gap-1.5 py-1.5 ps-3 pe-1 transition-transform active:scale-[0.97]", title_ session.title] content
          else button_ [type_ "button", class_ "flex cursor-pointer items-center gap-1.5 py-1.5 ps-3 pe-1 transition-transform active:scale-[0.97]", title_ session.title, hxGet_ $ urls.aiDockGet pid (Just session.conversationId) Nothing, hxTarget_ "#ai-dock", hxSwap_ "outerMorph", [__|on htmx:after:request set #ai-dock-open.checked to true|]] content
        dismiss_ True session

    -- Takes the conversation off the island; asking it something new brings it back.
    dismiss_ :: Bool -> Issues.CopilotSession -> Html ()
    dismiss_ inBubble session =
      button_
        [ type_ "button"
        , class_ $ bool "btn btn-ghost btn-xs btn-square text-iconNeutral" "me-1 grid size-5 shrink-0 cursor-pointer place-items-center rounded-full text-iconNeutral opacity-0 transition-opacity hover:bg-fillWeak hover:text-textStrong focus-visible:opacity-100 group-hover/bubble:opacity-100 pointer-coarse:opacity-100" inBubble
        , Aria.label_ $ "Dismiss " <> session.title
        , title_ "Dismiss from the island"
        , hxPost_ $ urls.aiDockVisibilityPost pid session.conversationId Issues.DockDismissed selectedId
        , hxTarget_ "#ai-dock"
        , hxSwap_ "outerMorph"
        ]
        $ faSprite_ "xmark" "regular" (bool "size-3.5" "size-2.5" inBubble)

    statusIcon_ :: Issues.RoutineRunStatus -> Html ()
    statusIcon_ = \case
      Issues.RunRunning -> faSprite_ "spinner" "regular" "size-3 animate-spin text-iconBrand"
      (Issues.RunSucceeded; Issues.RunNoFindings) -> faSprite_ "circle-check" "regular" "size-3 text-iconSuccess"
      Issues.RunFailed -> faSprite_ "triangle-exclamation" "regular" "size-3 text-iconError"
      Issues.RunTimedOut -> faSprite_ "triangle-exclamation" "regular" "size-3 text-iconWarning"
      Issues.RunCancelled -> faSprite_ "circle-xmark" "regular" "size-3 text-iconNeutral"

    panel_ :: OpenSession -> Html ()
    panel_ OpenSession{session, messages, calls} =
      section_
        [ id_ "ai-dock-panel"
        , role_ "dialog"
        , Aria.label_ "AI session"
        , class_ "pointer-events-auto hidden w-full max-w-[32rem] max-h-[min(36rem,calc(100dvh-6rem))] origin-bottom flex-col overflow-hidden rounded-2xl border border-strokeWeak bg-bgRaised shadow-[0_24px_48px_-16px_oklch(0_0_0/0.35)] transition-[opacity,translate,scale,display] transition-discrete duration-200 ease-(--ease-out-quint) group-has-[#ai-dock-open:checked]/dock:flex starting:translate-y-2 starting:scale-[0.98] starting:opacity-0 motion-reduce:transition-none"
        , [__|init set #ai-dock-open.checked to true then call #ai-dock-input.focus() end
              on keydown[key=='Escape'] set #ai-dock-open.checked to false|]
        ]
        do
          header_ [class_ "flex items-center gap-2 border-b border-strokeWeak py-2 ps-3 pe-2"] do
            statusIcon_ session.status
            h2_ [class_ "min-w-0 flex-1 truncate text-sm font-medium text-textStrong"] $ toHtml session.title
            a_ ([href_ $ threadUrl pid session.conversationId, class_ "btn btn-ghost btn-xs gap-1 text-textWeak"] <> navTabAttrs) $ "Open thread" >> faSprite_ "arrow-up-right-from-square" "regular" "size-3"
            label_ [Lucid.for_ "ai-dock-open", class_ "btn btn-ghost btn-xs btn-square text-iconNeutral", Aria.label_ "Minimize", title_ "Minimize (Esc)"] $ faSprite_ "chevron-down" "regular" "size-3.5"
            dismiss_ False session
          -- Reversed, the log stays pinned to its newest line as it grows, without script.
          div_ [id_ "ai-dock-log", class_ "flex min-h-0 grow flex-col-reverse overflow-y-auto px-4"] $ div_ do
            IssuePage.aiChatHistoryView_ (\href -> href_ (threadUrl pid session.conversationId <> href) : navTabAttrs) pid messages
            -- The history pairs a question with its answer; a request still running (or that ended unanswered) shows its steps instead.
            unless (((.role) <$> viaNonEmpty last messages) == Just Issues.ChatAssistant && session.status /= Issues.RunRunning) $ div_ [class_ "space-y-3 py-3"] do
              whenJust session.input \question -> div_ [class_ "flex items-start gap-2.5"] do
                IssuePage.chatAvatar_ "bg-fillWeak" "user" "text-textWeak"
                p_ [class_ "mt-0.5 whitespace-pre-wrap break-words text-sm text-textStrong"] $ toHtml question
              div_ [class_ "flex items-start gap-2.5"] do
                IssuePage.chatAvatar_ "bg-fillBrand-weak" "sparkles" "text-fillBrand-strong"
                ol_ [class_ "mt-1 min-w-0 flex-1 space-y-1.5 text-xs text-textWeak", Aria.label_ "Progress"] do
                  for_ (drop (length calls - 6) calls) \call -> li_ [class_ "flex items-center gap-2"] do
                    faSprite_ "check" "regular" "size-3 shrink-0 text-iconSuccess"
                    span_ [class_ "truncate"] $ toHtml $ maybe (T.replace "_" " " call.name) ("Opened " <>) (openedPath call)
                  li_ [class_ "flex items-center gap-2 text-textStrong", role_ "status"] case session.status of
                    Issues.RunRunning -> faSprite_ "spinner" "regular" "size-3 shrink-0 animate-spin text-iconBrand" >> maybe "Working…" (\(_, call) -> toHtml $ "Using this tab: " <> T.replace "_" " " (LLM.toolFunctionName $ LLM.toolCallFunction call) <> "…") pending
                    status -> statusIcon_ status >> toHtml (snd $ runStatus status)
          form_
            [ id_ "ai-dock-form"
            , class_ "border-t border-strokeWeak p-2"
            , hxPost_ $ urls.aiDockPost pid
            , hxTarget_ "#ai-dock"
            , hxSwap_ "outerMorph"
            , hxVals_ "js:{path: location.pathname + location.search, title: document.title}"
            , hxIndicator_ "#ai-dock-input-loader"
            , -- Only the draft clears: a whole-form reset would re-check "Can make changes" after a read-only send.
              [__|on htmx:after:request if event.detail.ctx.response.status < 400 set #ai-dock-input.value to '' end|]
            ]
            do
              input_ [type_ "hidden", name_ "conversation", value_ session.conversationId.toText]
              input_ [type_ "hidden", name_ "requestId", value_ dock.requestId.toText]
              promptField_ "ai-dock-input" "Ask a follow-up…" [term "hx-morph-skip" ""]
              label_ [class_ "mt-1.5 flex w-fit cursor-pointer items-center gap-1.5 px-1 text-xs text-textWeak"] do
                input_ $ [type_ "checkbox", name_ "allowActions", value_ "true", class_ "checkbox checkbox-xs", term "hx-morph-skip" ""] <> [checked_ | session.policy /= Issues.Observe]
                "Can make changes in this project"
