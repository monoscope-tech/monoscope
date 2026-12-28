-- | Datasets and prompts on the LLM pages: test cases saved from production conversations, and prompt
-- versions compared by the telemetry of the calls that used them.
module Pages.LLMLibrary (
  DatasetRow (..),
  selectDatasetRows,
  datasetColumns,
  promptColumns,
  CaseSource (..),
  caseForm_,
  newPrompt_,
  newItem_,
  exampleRows_,
  trashButton_,
  caseDraft,
  datasetGetH,
  datasetExportGetH,
  datasetDeleteH,
  datasetCasePostH,
  datasetCaseDeleteH,
  promptGetH,
  promptPostH,
  promptLivePostH,
  promptDeleteH,
  DatasetGet (..),
  DatasetDetail (..),
  PromptGet (..),
  PromptDetail (..),
  PromptUse (..),
  CaseForm (..),
  PromptForm (..),
  LiveForm (..),
  Saved (..),
  LibraryRejection (..),
) where

import Control.Lens ((^?))
import Data.Aeson qualified as AE
import Data.Aeson.Lens (key, _String)
import Data.Char (isAlphaNum)
import Data.Default (def)
import Data.Effectful.Hasql (Hasql)
import Data.Effectful.Hasql qualified as Hasql
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Vector qualified as V
import Effectful (Eff, IOE, (:>))
import Effectful.Concurrent (Concurrent)
import Effectful.Concurrent.Async (concurrently)
import Effectful.Error.Static (throwError)
import Effectful.Labeled (Labeled)
import Effectful.Log (Log)
import Effectful.Log qualified as Log
import Effectful.Reader.Static (ask)
import Effectful.Time qualified as Time
import Hasql.Interpolate qualified as HI
import Lucid
import Lucid.Aria qualified as Aria
import Lucid.Htmx (hxConfirm_, hxDelete_, hxPost_, hxSwap_)
import Lucid.Hyperscript (__)
import Models.Apis.LLMLibrary qualified as Library
import Models.Ids qualified as Projects
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects qualified as ProjectsM
import NeatInterpolation (text)
import Pages.BodyWrapper (BWConfig (..), PageCtx (..), highlightJs_, mkPageCtx)
import Pages.Components (BadgeColor (..), FieldCfg (..), FieldSize (..), copyButton_, disclosure_, formField_, localTimeFmt_, primaryButton_, segmented_, tonePill_)
import Pages.Containers (mkWindow, mkWindowOr)
import Pages.GenAIMessages (Call (..), genAIMessages, messageParts)
import Pages.LLMEvals (dash_, number_)
import Pages.LLMEvals qualified as Evals
import Pkg.Components.Table (Column, Config (..), Features (..), Table (..), col, fillCol, withAttrs)
import Pkg.Components.TimePicker qualified as TimePicker
import Pkg.DeriveUtils (UUIDId, unAesonTextMaybe)
import Pkg.GenAI qualified as GenAI
import Relude hiding (ask)
import Servant (Headers, addHeader, err404)
import Servant.API (Header)
import System.Config (AuthContext (..), EnvConfig (..))
import System.Types (ATAuthCtx, ActionResult, DB, Outcome (..), Refusal (..), RespHeaders, act, addRespHeaders, successToast)
import UnliftIO.Exception (tryAny)
import Utils (countNoun, encodeText, faSprite_, getDurationNSMS, hostPath, nonEmptyT, prettyPrintCount, toUriStr, truncateText)
import Web.ApiTypes (DatasetExport, exportDataset)
import Web.FormUrlEncoded (FromForm)
import Web.Links


-- * Datasets


-- | A dataset saved here, or one only known from the experiments that name it, with how often it ran and its last two runs, newest first.
-- @ran@ is Nothing when the runs could not be read.
data DatasetRow = DatasetRow {name :: Text, saved :: Maybe Library.Dataset, ran :: Maybe Int64, runs :: [Evals.Experiment]}


-- | Datasets in the order they last changed or ran, with the runs of the last 30 days. False when the
-- runs could not be read: the saved datasets live in another store, and still list.
selectDatasetRows :: (Concurrent :> es, DB es, IOE :> es, Labeled "timefusion" Hasql :> es, Log :> es, Time.Time :> es) => Projects.ProjectId -> Eff es (Bool, [DatasetRow])
selectDatasetRows pid = do
  window <- mkWindow Nothing Nothing (Just "30D")
  (saved, read') <- concurrently (Library.datasets pid Nothing) $ tryAny do
    (counts, runs) <- concurrently (Evals.countRuns pid window.fromTime window.toTime) $ Evals.selectExperiments pid window.fromTime window.toTime Evals.LastTwo
    totalled <- Evals.withTotals pid runs runs
    pure (counts, M.fromListWith (flip (<>)) [(name, [r]) | r <- totalled, Just name <- [r.dataset]])
  whenLeft_ read' \e -> Log.logAttention "LLM datasets listed without their runs" (pid, displayException e)
  let (counts, runs) = fromRight mempty read'
      stored = M.fromList [(d.name, d) | d <- saved]
      active d = max ((.updatedAt) <$> d.saved) ((.started) <$> listToMaybe d.runs)
  -- A browser resolves "." and ".." away as path segments, so such a dataset has no page to open.
  pure (isRight read', sortWith (Down . active) [DatasetRow{name, saved = M.lookup name stored, ran = M.findWithDefault 0 name counts <$ rightToMaybe read', runs = M.findWithDefault [] name runs} | name <- S.toList $ M.keysSet stored <> M.keysSet counts, name `notElem` [".", ".."]])


datasetColumns :: [Column DatasetRow]
datasetColumns =
  [ col "Dataset" (span_ [class_ "font-medium text-textStrong"] . toHtml . (.name)) & fillCol
  , col "Cases" (\d -> maybe dash_ number_ $ (prettyPrintCount . fromIntegral . (.cases) <$> d.saved) <|> (prettyPrintCount . round <$> (listToMaybe d.runs >>= (.cases)))) & withAttrs [class_ "w-20 text-right"]
  , col "Last run" (maybe dash_ (\r -> maybe (unless r.failed dash_) (Evals.digest_ . Evals.PassRate) r.passRate >> Evals.runBadge_ r) . listToMaybe . (.runs)) & withAttrs [class_ "sm:min-w-44"]
  , col "Change" (Evals.change_ . join . listToMaybe . Evals.passChanges . (.runs)) & withAttrs [class_ "w-24 whitespace-nowrap text-right"]
  , col "Runs" (maybe dash_ (number_ . prettyPrintCount . fromIntegral) . (.ran)) & withAttrs [class_ "w-20 text-right max-md:hidden"]
  , col "Last activity" (maybe dash_ (localTimeFmt_ "MMM dd, HH:mm") . (\d -> max ((.updatedAt) <$> d.saved) ((.started) <$> listToMaybe d.runs))) & withAttrs [class_ "w-32 whitespace-nowrap max-md:hidden"]
  ]


-- | What a conversation's last model call was asked and answered: the draft of a test case.
caseDraft :: [Call] -> (Text, Text)
caseDraft steps = fromMaybe ("", "") $ viaNonEmpty last [d | s <- steps, let d = (said "user" (messages "input" s), said "assistant" (messages "output" s)), fst d /= ""]
  where
    messages dir s = genAIMessages (unAesonTextMaybe s.attributes) dir
    said role ms = fromMaybe "" $ viaNonEmpty last [t | m <- ms, let (r, parts) = messageParts m, r == role, let t = T.strip $ T.intercalate "\n" $ mapMaybe textOf parts, not (T.null t)]
    textOf p = case p of
      AE.String s -> Just s
      _ -> guard (maybe True (== "text") $ p ^? key "type" . _String) *> p ^? key "content" . _String


-- | Where a test case comes from: a conversation (its key, the project's datasets, its question and answer), or typed by hand.
data CaseSource = FromConversation Text [Text] (Text, Text) | NewDataset | AddTo Text


-- | Saves a test case, a conversation's answer corrected first where it was wrong.
caseForm_ :: Projects.ProjectId -> CaseSource -> Html ()
caseForm_ pid source = form_ [class_ "flex flex-col gap-3", hxPost_ (urls.traces pid).llmDatasetCasePost, hxSwap_ "none"] do
  case source of
    FromConversation conversation names _ -> do
      input_ [type_ "hidden", name_ "conversation", value_ conversation]
      datasetField (fromMaybe "" $ viaNonEmpty head names) [list_ "llm-datasets"]
      datalist_ [id_ "llm-datasets"] $ forM_ names \n -> option_ [value_ n] ""
    NewDataset -> datasetField "" []
    AddTo name -> input_ [type_ "hidden", name_ "dataset", value_ name]
  formField_ FieldSm def{inputType = "textarea", value = input, placeholder = "Where is order 12?", extraAttrs = [rows_ "3"], inputId = Just "case-input"} (case source of NewDataset -> "First input"; FromConversation{}; AddTo _ -> "Input") "input" True Nothing
  formField_ FieldSm def{inputType = "textarea", value = output, placeholder = "It ships on Monday.", extraAttrs = [rows_ "4"], inputId = Just "case-expected", info = Just expectedHelp} "Expected answer" "expected" False Nothing
  case source of
    FromConversation{} -> button_ [type_ "submit", class_ "btn btn-sm self-start"] "Save test case"
    NewDataset -> div_ $ primaryButton_ [type_ "submit"] "Create dataset"
    AddTo _ -> div_ $ primaryButton_ [type_ "submit"] "Add case"
  where
    datasetField value attrs = formField_ FieldSm def{placeholder = "support-questions", value, extraAttrs = [maxlength_ "80", autocomplete_ "off"] <> attrs, inputId = Just "case-dataset"} "Dataset" "dataset" True Nothing
    ((input, output), expectedHelp) = case source of
      FromConversation _ _ draft -> (draft, "Correct this if the agent got it wrong. Evaluators compare new answers with it.")
      NewDataset; AddTo _ -> (("", ""), "What a right answer says. Evaluators compare new answers with it.")


data CaseForm = CaseForm {dataset :: Text, input :: Text, expected :: Maybe Text, conversation :: Maybe Text}
  deriving stock (Generic)
  deriving anyclass (FromForm)


data LibraryRejection = NameInvalid | TextInvalid | DatasetFull | NotThere
  deriving stock (Eq, Show)


instance Refusal LibraryRejection where
  refusalMessage = \case
    NameInvalid -> "Enter a name of up to 80 characters, without slashes"
    TextInvalid -> "Enter some text, up to 100,000 characters"
    DatasetFull -> "A dataset holds up to " <> show Library.maxCases <> " cases and " <> show (Library.maxDatasetBytes `div` (1024 * 1024)) <> " MB of text; delete some or start another"
    NotThere -> "It no longer exists. Reload the page."


data Saved = CaseSaved Text | CaseAdded Projects.ProjectId Text | CaseDeleted Projects.ProjectId Text | DatasetDeleted Projects.ProjectId | VersionSaved Projects.ProjectId Text Int32 | WentLive Projects.ProjectId Text Int32 | PromptDeleted Projects.ProjectId
  deriving stock (Eq, Show)


instance Outcome Saved where
  outcomeRedirect = \case
    CaseSaved _ -> Nothing
    CaseAdded pid name -> Just $ (urls.traces pid).llmDatasetGetH name
    CaseDeleted pid name -> Just $ (urls.traces pid).llmDatasetGetH name
    DatasetDeleted pid -> Just $ tab pid "datasets"
    PromptDeleted pid -> Just $ tab pid "prompts"
    VersionSaved pid name _ -> Just $ (urls.traces pid).llmPromptGetH name Nothing Nothing Nothing
    WentLive pid name _ -> Just $ (urls.traces pid).llmPromptGetH name Nothing Nothing Nothing
    where
      tab pid v = (urls.traces pid).llmGetH (Just v) Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing
  outcomeToast =
    Just . \case
      CaseSaved name -> successToast $ "Saved to " <> name
      CaseAdded _ name -> successToast $ "Saved to " <> name
      CaseDeleted _ _ -> "Case deleted"
      DatasetDeleted _ -> "Dataset deleted"
      PromptDeleted _ -> "Prompt deleted"
      VersionSaved _ _ v -> successToast $ "Saved version " <> show v
      WentLive _ _ v -> successToast $ "Version " <> show v <> " is live"


validName, validText :: Text -> Bool
validName n = not (T.null n) && T.length n <= 80 && T.all (/= '/') n && n `notElem` [".", ".."] -- browsers resolve these away as path segments
validText t = not (T.null t) && T.length t <= 100_000


datasetCasePostH :: Projects.ProjectId -> CaseForm -> ATAuthCtx (ActionResult LibraryRejection Saved)
datasetCasePostH pid form = act do
  _ <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  let (name, input, expected, conversation) = (T.strip form.dataset, T.strip form.input, nonEmptyT $ T.strip <$> form.expected, nonEmptyT form.conversation)
  if
    | not (validName name) -> pure $ Left NameInvalid
    | not (all validText $ input : toList expected) -> pure $ Left TextInvalid
    | otherwise -> bool (Left DatasetFull) (Right $ maybe (CaseAdded pid name) (const $ CaseSaved name) conversation) <$> Library.saveCase pid name input expected conversation


datasetCaseDeleteH :: Projects.ProjectId -> Text -> UUIDId "llm_dataset_case" -> ATAuthCtx (ActionResult LibraryRejection Saved)
datasetCaseDeleteH pid name cid = act do
  _ <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  bool (Left NotThere) (Right $ CaseDeleted pid name) <$> Library.deleteCase pid cid


datasetDeleteH :: Projects.ProjectId -> Text -> ATAuthCtx (ActionResult LibraryRejection Saved)
datasetDeleteH pid name = act do
  _ <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  bool (Left NotThere) (Right $ DatasetDeleted pid) <$> Library.deleteDataset pid name


data DatasetDetail = DatasetDetail {pid :: Projects.ProjectId, host :: Text, name :: Text, saved :: Maybe Library.Dataset, cases :: [Library.DatasetCase], runs :: [Evals.Experiment]}


newtype DatasetGet = DatasetPage (PageCtx DatasetDetail)
  deriving newtype (ToHtml)


libraryCtx :: Projects.ProjectId -> Text -> Text -> BWConfig -> BWConfig
libraryCtx pid view title bw =
  bw
    { pageTitle = "LLM & Agents"
    , pageTitleUrl = Just $ (urls.traces pid).llmGetH (Just view) Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing
    , pageTitleSuffix = Just $ truncateText 60 title
    , menuItem = Just "LLM & Agents"
    }


datasetGetH :: Projects.ProjectId -> Text -> ATAuthCtx (RespHeaders DatasetGet)
datasetGetH pid name = do
  (_, _, bw) <- mkPageCtx pid
  ctx <- ask @AuthContext
  saved <- Library.datasetByName pid name
  window <- mkWindow Nothing Nothing (Just "30D")
  (cases, runs) <-
    concurrently (maybe (pure []) (Library.datasetCases (Just $ fromIntegral shownText + 1) . (.id)) saved)
      $ (\rs -> Evals.withTotals pid rs $ take (shownRuns + 1) rs)
      =<< Evals.selectExperiments pid window.fromTime window.toTime (Evals.RunsOf name)
  addRespHeaders $ DatasetPage $ PageCtx (libraryCtx pid "datasets" name bw) DatasetDetail{pid, host = hostPath ctx.config.hostUrl "", name, saved, cases, runs}


datasetExportGetH :: Projects.ProjectId -> Text -> ATAuthCtx (Headers '[Header "Content-Disposition" Text] DatasetExport)
datasetExportGetH pid name = do
  _ <- ProjectsM.sessionAndProject pid
  dataset <- maybe (throwError err404) pure =<< Library.datasetByName pid name
  addHeader "attachment; filename=\"dataset.json\"" . exportDataset name <$> Library.datasetCases Nothing dataset.id


instance ToHtml DatasetDetail where
  toHtml = toHtmlRaw . datasetDetail_
  toHtmlRaw = toHtml


page_ :: Html () -> Html ()
page_ = div_ [class_ "mx-auto flex w-full max-w-7xl flex-col gap-5 p-4"]


heading_ :: Text -> Text -> Html () -> Html ()
heading_ title sub actions = header_ [class_ "flex flex-wrap items-end justify-between gap-3"] do
  div_ [class_ "flex min-w-0 flex-col gap-1"] do
    h2_ [class_ "text-xl font-semibold text-textStrong break-words"] $ toHtml title
    p_ [class_ "text-sm text-textWeak"] $ toHtml sub
  div_ [class_ "flex flex-wrap items-center gap-2"] actions


-- | Code to copy, under a line that says how to set it up. @lang@ is a highlight.js name; "plaintext" for prose.
snippet_ :: Text -> Html () -> Text -> Html ()
snippet_ lang setup code = div_ [class_ "mt-2 rounded-lg border border-strokeWeak bg-fillWeaker"] do
  div_ [class_ "flex items-center justify-between gap-3 border-b border-strokeWeak py-1.5 pe-1.5 ps-3"] do
    span_ [class_ "min-w-0 text-xs text-textWeak break-words"] setup
    copyButton_ "btn btn-xs shrink-0" "h-3 w-3" "my parentElement's nextElementSibling's textContent" []
  pre_ [class_ "whitespace-pre-wrap break-words p-3 text-xs text-textStrong [&_.hljs-comment]:!text-textWeak [&_code]:!bg-transparent [&_code]:!p-0"] $ code_ [class_ $ "language-" <> lang] $ toHtml code


-- | How many runs a dataset's page lists; one more is read, for the last one's change.
shownRuns :: Int
shownRuns = 10


-- | Ways to run a dataset, as (id, its panel's class, label, setup, code). A run is read by its span attributes
-- alone, so any language will do; "Other language" says so to a coding assistant.
runSnippets :: DatasetDetail -> [(Text, Text, Text, Html (), Text)]
runSnippets d =
  [ ("cli", "group-has-[#run-cli:checked]/run:block", "Command line", "Works with an agent in any language. Needs the " >> a_ [class_ "text-textBrand hover:underline", href_ "https://github.com/monoscope-tech/monoscope/blob/master/docs/cli.md#test-an-ai-agent-with-a-dataset", target_ "_blank", rel_ "noopener"] "Monoscope CLI" >> " 0.6.34 or later.", cli)
  , ("python", "group-has-[#run-python:checked]/run:block", "Python", setup "pip install httpx opentelemetry-sdk opentelemetry-exporter-otlp-proto-http", python)
  , ("typescript", "group-has-[#run-typescript:checked]/run:block", "TypeScript", "Save as run.mts, then " >> setup "npm install @opentelemetry/api@1.9 @opentelemetry/sdk-trace-node@2 @opentelemetry/exporter-trace-otlp-proto@0.223", typescript)
  , ("other", "group-has-[#run-other:checked]/run:block", "Other language", "Paste this into your coding assistant. The script needs a " >> key_ >> ".", other)
  ]
  where
    -- npm versions are named because the newest exporter and SDK need different versions of the API.
    -- One key reads the dataset and sends the spans, which only full access allows; new keys default to ingest only.
    setup install = code_ [class_ "nohighlight"] (toHtml @Text install) >> ". Set MONOSCOPE_API_KEY to a " >> key_ >> "."
    key_ = a_ [class_ "text-textBrand hover:underline", href_ $ urls.apiGet d.pid] "Full access API key"
    url = d.host <> "api/v1/llm_datasets/" <> toUriStr d.name
    traces = d.host <> "v1/traces"
    dataset = decodeUtf8 @Text $ AE.encode d.name
    quoted = "'" <> T.replace "'" "'\\''" d.name <> "'"
    cli =
      [text|
        # Your agent has a URL: it gets {"input": question}, and answers with {"output": answer} or plain text
        monoscope llm-datasets run $quoted --name "prompt v2" --judge --url http://localhost:3000/chat

        # Or a command: it reads the question on stdin, and prints the answer
        monoscope llm-datasets run $quoted --name "prompt v2" --judge -- ./ask-agent

        # --judge has a model compare each answer with the expected one. For your own check, use --check COMMAND.
        # In CI, add --fail-under 90 to fail the job when fewer than 90% pass.
      |]
    python =
      [text|
        import json, os, httpx
        from opentelemetry import trace
        from opentelemetry.exporter.otlp.proto.http.trace_exporter import OTLPSpanExporter
        from opentelemetry.sdk.trace import TracerProvider
        from opentelemetry.sdk.trace.export import BatchSpanProcessor

        KEY = os.environ["MONOSCOPE_API_KEY"]

        def my_agent(question):
            raise SystemExit("Call your agent here, and return its answer as text")

        def passes(answer, expected):
            raise SystemExit("Return True when the answer is right. `expected` is what the dataset says a right answer says")

        provider = TracerProvider(shutdown_on_exit=False)  # a script stopped early reports nothing
        provider.add_span_processor(BatchSpanProcessor(OTLPSpanExporter("$traces", headers={"x-api-key": KEY})))
        tracer = provider.get_tracer("experiments")

        cases = httpx.get("$url", headers={"Authorization": f"Bearer {KEY}"}).raise_for_status().json()["cases"]
        results = []
        with tracer.start_as_current_span("experiment") as run:
            run.set_attributes({"gen_ai.operation.name": "experiment", "name": "prompt v2", "dataset_name": $dataset, "n_cases": len(cases)})
            for case in cases:
                with tracer.start_as_current_span("case") as span:
                    span.set_attributes({"case_name": case["name"], "inputs": case["inputs"], "expected_output": case["expected_output"] or ""})
                    try:
                        answer = my_agent(case["inputs"])
                    except Exception as e:  # shown as a crashed case; the rest still run
                        span.set_status(trace.StatusCode.ERROR, str(e))
                        continue
                    ok = bool(passes(answer, case["expected_output"]))
                    results.append(ok)
                    span.set_attributes({"output": answer, "assertions": json.dumps({"right answer": {"value": ok}})})
            if results:
                run.set_attribute("assertion_pass_rate", sum(results) / len(results))
        provider.shutdown()  # sends the last spans
        print(f"{sum(results)} of {len(cases)} passed")
      |]
    typescript =
      [text|
        import { SpanStatusCode } from "@opentelemetry/api";
        import { OTLPTraceExporter } from "@opentelemetry/exporter-trace-otlp-proto";
        import { BatchSpanProcessor, NodeTracerProvider } from "@opentelemetry/sdk-trace-node";

        type Case = { name: string; inputs: string; expected_output: string | null };
        const key = process.env.MONOSCOPE_API_KEY!;

        async function myAgent(question: string): Promise<string> {
          console.error("Call your agent here, and return its answer as text");
          process.exit(1);
        }

        async function passes(answer: string, expected: string | null): Promise<boolean> {
          console.error("Return true when the answer is right. `expected` is what the dataset says a right answer says");
          process.exit(1);
        }

        const exporter = new OTLPTraceExporter({ url: "$traces", headers: { "x-api-key": key } });
        const provider = new NodeTracerProvider({ spanProcessors: [new BatchSpanProcessor(exporter)] });
        provider.register();
        const tracer = provider.getTracer("experiments");

        const res = await fetch("$url", { headers: { Authorization: "Bearer " + key } });
        if (!res.ok) throw new Error("Could not read the dataset: " + res.status);
        const { cases } = (await res.json()) as { cases: Case[] };
        const results: boolean[] = [];
        await tracer.startActiveSpan("experiment", async (run) => {
          run.setAttributes({ "gen_ai.operation.name": "experiment", name: "prompt v2", dataset_name: $dataset, n_cases: cases.length });
          for (const c of cases) {
            await tracer.startActiveSpan("case", async (span) => {
              span.setAttributes({ case_name: c.name, inputs: c.inputs, expected_output: c.expected_output ?? "" });
              let answer: string;
              try {
                answer = await myAgent(c.inputs);
              } catch (e) { // shown as a crashed case; the rest still run
                span.setStatus({ code: SpanStatusCode.ERROR, message: String(e) });
                span.end();
                return;
              }
              const ok = await passes(answer, c.expected_output);
              results.push(ok);
              span.setAttributes({ output: answer, assertions: JSON.stringify({ "right answer": { value: ok } }) });
              span.end();
            });
          }
          if (results.length) run.setAttribute("assertion_pass_rate", results.filter(Boolean).length / results.length);
          run.end();
        });
        await provider.shutdown(); // sends the last spans
        console.log(results.filter(Boolean).length + " of " + cases.length + " passed");
      |]
    other =
      [text|
        Write a script, in this repository's language, that tests our AI agent with a Monoscope dataset and sends the result as OpenTelemetry spans. Read the API key, which needs full access, from MONOSCOPE_API_KEY.

        1. GET $url with the header "Authorization: Bearer <key>". It returns {"cases": [{"name", "inputs", "expected_output"}]}; expected_output can be null.
        2. Start a root span "experiment" with these attributes: gen_ai.operation.name = "experiment", name = a label for the version under test (take it as an argument), dataset_name = $dataset, n_cases = the number of cases (integer).
        3. For each case, start a direct child span "case" with case_name, inputs and expected_output. Ask the agent `inputs`, with that span active so the agent's own spans nest under it.
        4. If the agent fails, set the case span's status to error with the message, and go on with the next case.
        5. Otherwise decide whether the answer passes, and set output (the answer) and assertions, a JSON string: {"right answer": {"value": true, "reason": "why"}}.
        6. On the root span set assertion_pass_rate: passed divided by the cases that got an answer, from 0 to 1. Leave it out when none did.
        7. Export over OTLP/HTTP to $traces with the header "x-api-key: <key>". Flush before the script exits, and print how many passed.

        expected_output often describes a right answer instead of quoting one, so do not compare for equality. Look at the cases, then ask me how an answer should be checked.
      |]


datasetDetail_ :: DatasetDetail -> Html ()
datasetDetail_ d = page_ do
  highlightJs_
  heading_ d.name (maybe (bool "No cases saved here. Listed from the experiments that name it." "No cases saved here, and no experiments in the last 30 days." $ null d.runs) (const $ countNoun (length d.cases) "case") d.saved) $ when (isJust d.saved) do
    a_ [class_ "btn btn-sm", href_ $ (urls.traces d.pid).llmDatasetExportGetH d.name, download_ $ d.name <> ".json"] $ faSprite_ "download" "regular" "h-3.5 w-3.5" >> "Download JSON"
    button_ [type_ "button", class_ "btn btn-sm btn-ghost text-textError", hxDelete_ $ (urls.traces d.pid).llmDatasetDelete d.name, hxConfirm_ $ "Delete “" <> d.name <> "” and its " <> countNoun (length d.cases) "case" <> "? Its experiments stay listed.", hxSwap_ "none"] "Delete dataset"
  when (isJust d.saved && not (null d.cases))
    $ disclosure_ [class_ "group/run rounded-xl border border-strokeWeak bg-bgRaised px-4 py-3"] "text-sm font-medium text-textStrong" (div_ [class_ "flex min-w-0 flex-col"] $ "Test your agent" >> span_ [class_ "text-xs font-normal text-textWeak"] (toHtml purpose))
    $ div_ [class_ "mt-3"] do
      segmented_ "flex w-max max-w-full gap-0.5 rounded-lg bg-fillWeak p-0.5 text-xs" "Language" "run-with" "run-" [(lang, label) | (lang, _, label, _, _) <- runSnippets d]
      forM_ (runSnippets d) \(lang, shown, _, setup, code) -> div_ [class_ $ "hidden " <> shown] $ snippet_ (case lang of "cli" -> "bash"; "other" -> "plaintext"; _ -> lang) setup code
  unless (null d.runs) $ section_ [class_ "flex flex-col gap-2"] do
    h3_ [class_ "text-sm font-semibold text-textStrong"] "Experiments, last 30 days"
    toHtml
      Table
        { columns = Evals.experimentColumns $ Just \r -> join $ M.lookup r.spanId changes
        , rows = V.fromList $ take shownRuns d.runs
        , features = def{rowLink = Just \r -> (urls.traces d.pid).llmExperimentGetH r.spanId Nothing Nothing Nothing (Just "30D")}
        , config = def{renderAsTable = True}
        }
  when (isJust d.saved || not (null d.runs)) $ section_ [class_ "flex flex-col gap-2"] do
    h3_ [class_ "text-sm font-semibold text-textStrong"] "Cases"
    newItem_ (null d.cases) "Add case" $ caseForm_ d.pid $ AddTo d.name
    when (isJust d.saved) $ toHtml Table{columns = caseColumns, rows = V.fromList d.cases, features = def{rowAttrs = Just $ const [class_ "group/row align-top"]}, config = def{renderAsTable = True}}
  where
    changes = M.fromList $ zip (map (.spanId) d.runs) (Evals.passChanges d.runs)
    purpose = "Ask it " <> bool "these " "this " (length d.cases == 1) <> countNoun (length d.cases) "question" <> " before you ship a change, " <> bool "and compare the answers with your last run." "and see which it gets right." (null d.runs)
    caseColumns =
      [ col "Input" (clamp_ . (.input)) & withAttrs [class_ "min-w-48"]
      , col "Expected answer" (maybe dash_ clamp_ . (.expected)) & withAttrs [class_ "min-w-48"]
      , col "From" (maybe dash_ (\url -> a_ [class_ "text-textBrand hover:underline", href_ url] "Conversation") . Evals.originUrl d.pid) & withAttrs [class_ "w-32"]
      , col "" (\c -> trashButton_ ("Delete case " <> c.name) ((urls.traces d.pid).llmDatasetCaseDelete d.name c.id) "Delete this case?") & withAttrs [class_ "w-12 text-right"]
      ]


trashButton_ :: Text -> Text -> Text -> Html ()
trashButton_ label url confirm = button_ [type_ "button", class_ "btn btn-xs btn-ghost", Aria.label_ label, hxDelete_ url, hxConfirm_ confirm, hxSwap_ "none"] $ faSprite_ "trash" "regular" "h-3.5 w-3.5"


-- | How much of a case's text its page shows.
shownText :: Int
shownText = 800


clamp_ :: Text -> Html ()
clamp_ = span_ [class_ "line-clamp-4 whitespace-pre-wrap break-words text-xs text-textStrong"] . toHtml . truncateText shownText


-- * Prompts


promptColumns :: [Column Library.Prompt]
promptColumns =
  [ col "Prompt" (span_ [class_ "font-medium text-textStrong"] . toHtml . (.name)) & fillCol
  , col "Live" (\p -> tonePill_ SuccessBadge $ "v" <> show p.live) & withAttrs [class_ "w-20"]
  , col "Versions" (number_ . show . (.latest)) & withAttrs [class_ "w-24 text-right"]
  , col "Updated" (localTimeFmt_ "MMM dd, HH:mm" . (.updatedAt)) & withAttrs [class_ "w-32 whitespace-nowrap"]
  ]


data PromptForm = PromptForm {name :: Text, template :: Text, note :: Maybe Text}
  deriving stock (Generic)
  deriving anyclass (FromForm)


newtype LiveForm = LiveForm {version :: Int32}
  deriving stock (Generic)
  deriving anyclass (FromForm)


-- | The form for a new prompt or, given a prompt's name and newest template, its next version.
newPrompt_ :: Projects.ProjectId -> Bool -> Maybe (Text, Text) -> Html ()
newPrompt_ pid open current = newItem_ open (maybe "New prompt" (const "New version") current) $ promptForm_ pid current


-- | A form behind its title. A page refresh leaves it alone: it holds what someone is writing.
newItem_ :: Bool -> Html () -> Html () -> Html ()
newItem_ open title form = details_ ([class_ "group/new rounded-xl border border-strokeWeak bg-bgRaised", term "hx-morph-skip" ""] <> [open_ "" | open]) do
  summary_ [class_ "flex cursor-pointer list-none items-center gap-3 px-4 py-3 text-sm font-semibold text-textStrong [&::-webkit-details-marker]:hidden"] do
    span_ [class_ "grid h-6 w-6 place-items-center rounded-md bg-fillBrand-strong text-white"] $ faSprite_ "plus" "regular" "h-3 w-3"
    span_ [class_ "flex-1"] title
    faSprite_ "chevron-down" "regular" "h-3.5 w-3.5 text-iconNeutral transition-transform group-open/new:rotate-180"
  div_ [class_ "border-t border-strokeWeak p-4"] form


-- | Starting points that fill the form around them, as (heading, grid classes, [(name, what it is, values by
-- field name)]). A field still holding what an example put there is not the reader's own; filling over text
-- that is offers it back.
exampleRows_ :: [(Text, Text, [(Text, Text, [(Text, Text)])])] -> Html ()
exampleRows_ groups = div_ [class_ "flex flex-col gap-2", data_ "examples" "", fill] do
  span_ [class_ "text-xs font-medium text-textStrong"] "Start from an example"
  div_ [class_ "grid gap-x-4 gap-y-3 sm:grid-cols-2 xl:grid-cols-4 max-sm:max-h-72 max-sm:overflow-y-auto"] $ forM_ groups \(heading, grid, rows) ->
    div_ [class_ $ "grid content-start gap-x-4 " <> grid, role_ "group", Aria.label_ $ T.stripEnd $ "Examples " <> heading] do
      unless (T.null heading) $ span_ [class_ "col-span-full pb-1 text-xs text-textWeak"] $ toHtml heading
      forM_ rows \(name, about, values) ->
        button_
          [ type_ "button"
          , class_ "-mx-2 flex min-w-0 cursor-pointer flex-col gap-0.5 rounded-lg px-2 py-1.5 text-start transition-colors hover:bg-fillBrand-weak focus-visible:outline-2"
          , title_ about
          , data_ "fill" $ decodeUtf8 $ AE.encode $ M.fromList values
          , [__|on click
              set form to my form
              for field in form.elements
                if field.defaultValue is not undefined and field.type is not 'radio' and field.value is not field.defaultValue
                  make a FormData from form called typed
                  set form.typed to Object.fromEntries(typed)
                  remove @hidden from the first <[data-undo-example]/> in form
                  break
                end
              end
              send fill(values: JSON.parse(@data-fill), example: true) to closest <[data-examples]/>|]
          ]
          do
            span_ [class_ "text-xs font-medium text-textBrand"] $ toHtml name
            span_ [class_ "line-clamp-2 text-xs text-textWeak"] $ toHtml about
  div_ [role_ "status"]
    $ p_ [hidden_ "", data_ "undo-example" "", class_ "text-xs text-textWeak"]
    $ "The example replaced what you typed. "
    >> button_
      [ type_ "button"
      , class_ "cursor-pointer font-medium text-textBrand underline underline-offset-2"
      , [__|on click
          add @hidden to closest <[data-undo-example]/>
          send fill(values: my form.typed, example: false) to closest <[data-examples]/>|]
      ]
      "Undo"
  where
    -- Field by field: hyperscript sets a property of a radio group on every radio in it.
    fill =
      [__|on fill(values, example)
          set form to closest <form/>
          for field in form.elements
            set given to values[field.name]
            if given is not undefined
              if field.type is 'radio'
                set field.checked to (field.value is given)
              else
                set field.value to given
                if example set field.defaultValue to given end
              end
            end
          end
          send change to form|]


promptForm_ :: Projects.ProjectId -> Maybe (Text, Text) -> Html ()
promptForm_ pid current = form_ [class_ "flex flex-col gap-3", hxPost_ (urls.traces pid).llmPromptPost, hxSwap_ "none"] do
  case current of
    Just (name, _) -> input_ [type_ "hidden", name_ "name", value_ name]
    Nothing -> do
      exampleRows_ [("", "col-span-full sm:grid-cols-3", [(title, about, [("name", name), ("template", template)]) | (title, about, name, template) <- starters])]
      formField_ FieldSm def{placeholder = "support-reply", extraAttrs = [maxlength_ "80"], inputId = Just "prompt-name"} "Name" "name" True Nothing
  formField_ FieldSm def{inputType = "textarea", value = foldMap snd current, placeholder = "You help customers of {{company}}. Answer from the order record only.", extraAttrs = [rows_ "8", class_ "font-mono"], inputId = Just "prompt-template", info = Just "Write variables as {{name}}. Your code fills them in."} "Template" "template" True Nothing
  when (isJust current) $ formField_ FieldSm def{placeholder = "Shorter, names the order", extraAttrs = [maxlength_ "500"], inputId = Just "prompt-note"} "What changed" "note" False Nothing
  primaryButton_ [type_ "submit", class_ "self-start"] $ maybe "Create prompt" (const "Save new version") current
  where
    starters :: [(Text, Text, Text, Text)]
    starters =
      [ ("Answer a customer", "Replies from a record you pass in, and says when the answer is not there.", "support-reply", "You help customers of {{company}}.\n\nAnswer the question using only this record:\n{{record}}\n\nQuestion: {{question}}\n\nIf the record does not hold the answer, say so and offer to pass them to a person.")
      , ("Summarize a ticket", "Three sentences on what they want, what was tried and what is open.", "ticket-summary", "Summarize this support ticket for the {{team}} team in at most three sentences. Say what the customer wants, what has been tried, and what is still open.\n\n{{ticket}}")
      , ("Sort into categories", "Replies with one category from a list you pass in.", "message-category", "Put the message below into exactly one of these categories: {{categories}}\n\nMessage: {{message}}\n\nReply with the category name only.")
      ]


promptPostH :: Projects.ProjectId -> PromptForm -> ATAuthCtx (ActionResult LibraryRejection Saved)
promptPostH pid form = act do
  (sess, _) <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  let name = T.strip form.name
  if
    | not (validName name) -> pure $ Left NameInvalid
    | not (validText form.template) || T.null (T.strip form.template) -> pure $ Left TextInvalid
    | otherwise -> Right . VersionSaved pid name <$> Library.savePromptVersion pid (Just sess.user.id) name form.template (T.take 500 <$> nonEmptyT (T.strip <$> form.note))


promptLivePostH :: Projects.ProjectId -> Text -> LiveForm -> ATAuthCtx (ActionResult LibraryRejection Saved)
promptLivePostH pid name form = act do
  _ <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  bool (Left NotThere) (Right $ WentLive pid name form.version) <$> Library.setLiveVersion pid name form.version


promptDeleteH :: Projects.ProjectId -> Text -> ATAuthCtx (ActionResult LibraryRejection Saved)
promptDeleteH pid name = act do
  _ <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  bool (Left NotThere) (Right $ PromptDeleted pid) <$> Library.deletePrompt pid name


-- | How a prompt version did in production, from the calls that name it in @gen_ai.prompt.*@. Latency and
-- cost are averages over the calls that report one: a call sent as a log has no duration.
data PromptUse = PromptUse {version :: Text, calls :: Int64, errors :: Int64, latency :: Maybe Double, cost :: Maybe Double}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


-- | By version, whether an SDK wrote it as 3 or v3.
selectPromptUse :: Labeled "timefusion" Hasql :> es => Projects.ProjectId -> UTCTime -> UTCTime -> Text -> Eff es [PromptUse]
selectPromptUse pid from to name =
  Hasql.withHasqlTimefusion
    $ Hasql.interp
      [HI.sql| SELECT COALESCE(regexp_replace(attributes -> 'gen_ai' -> 'prompt' ->> 'version', '^v', ''), ''), count(*)::bigint, sum(CASE WHEN status_code = 'ERROR' THEN 1 ELSE 0 END)::bigint,
          avg(duration)::float8, avg(attributes___gen_ai___usage___cost)::float8
        FROM otel_logs_and_spans
        WHERE project_id = #{pid.toText} AND timestamp >= #{from} AND timestamp <= #{to}
          AND attributes___gen_ai___operation___name = ANY(#{V.fromList GenAI.inferenceOps}) AND attributes -> 'gen_ai' -> 'prompt' ->> 'name' = #{name}
        GROUP BY 1 |]


data PromptDetail = PromptDetail {pid :: Projects.ProjectId, host :: Text, window :: TimePicker.TimeWindow, prompt :: Library.Prompt, versions :: [Library.PromptVersion], uses :: Map Text PromptUse}


newtype PromptGet = PromptPage (PageCtx PromptDetail)
  deriving newtype (ToHtml)


promptGetH :: Projects.ProjectId -> Text -> Maybe Text -> Maybe Text -> Maybe Text -> ATAuthCtx (RespHeaders PromptGet)
promptGetH pid name fromP toP sinceP = do
  (_, _, bw) <- mkPageCtx pid
  ctx <- ask @AuthContext
  prompt <- maybe (throwError err404) pure =<< Library.promptByName pid name
  window <- mkWindowOr "7D" fromP toP sinceP
  (versions, uses) <-
    concurrently (Library.promptVersions prompt.id Nothing)
      $ M.fromList
      . map (\u -> (u.version, u))
      <$> selectPromptUse pid window.fromTime window.toTime name
  addRespHeaders $ PromptPage $ PageCtx (libraryCtx pid "prompts" name bw){pageActions = Just $ TimePicker.liveDataControls_ Nothing window.currentRange Nothing TimePicker.RefreshOnly} PromptDetail{pid, host = hostPath ctx.config.hostUrl "", window, prompt, versions, uses}


instance ToHtml PromptDetail where
  toHtml = toHtmlRaw . promptDetail_
  toHtmlRaw = toHtml


promptDetail_ :: PromptDetail -> Html ()
promptDetail_ d = page_ do
  highlightJs_
  heading_ d.prompt.name ("v" <> show d.prompt.live <> " live · " <> countNoun (length d.versions) "version")
    $ button_ [type_ "button", class_ "btn btn-sm btn-ghost text-textError", hxDelete_ $ (urls.traces d.pid).llmPromptDelete d.prompt.name, hxConfirm_ $ "Delete “" <> d.prompt.name <> "” and every version? Applications fetching it will get an error.", hxSwap_ "none"] "Delete prompt"
  disclosure_ [class_ "rounded-xl border border-strokeWeak bg-bgRaised px-4 py-3"] "text-sm font-medium text-textStrong" "Use it in your code"
    $ snippet_ "python" "Python"
    $ unlines
      [ "import os, httpx"
      , ""
      , "p = httpx.get(\"" <> d.host <> "api/v1/llm_prompts/" <> toUriStr d.prompt.name <> "\", headers={\"Authorization\": f\"Bearer {os.environ['MONOSCOPE_API_KEY']}\"}).raise_for_status().json()"
      , "system = p[\"template\"]" <> foldMap (\(slot, v) -> ".replace(" <> encodeText slot <> ", " <> T.map (\c -> if isAlphaNum c then c else '_') v <> ")") (maybe [] (Library.templateSlots . (.template)) live)
      , ""
      , "# On the model call's span, so each version's calls are counted here:"
      , "span.set_attributes({\"gen_ai.prompt.name\": p[\"name\"], \"gen_ai.prompt.version\": str(p[\"version\"])})"
      ]
  newPrompt_ d.pid False $ (d.prompt.name,) . (.template) <$> viaNonEmpty head d.versions
  div_ [class_ "flex flex-col gap-3"] $ forM_ d.versions \v -> article_ [class_ "flex flex-col gap-3 rounded-xl border border-strokeWeak bg-bgRaised p-4"] do
    div_ [class_ "flex flex-wrap items-center gap-x-3 gap-y-1"] do
      h3_ [class_ "text-sm font-semibold text-textStrong"] $ "Version " >> show v.version
      when (v.version == d.prompt.live) $ tonePill_ SuccessBadge "Live"
      whenJust v.note $ span_ [class_ "min-w-0 text-sm text-textStrong break-words"] . toHtml
      span_ [class_ "text-xs text-textWeak"] $ whenJust v.author (\a -> toHtml a >> " · ") >> localTimeFmt_ "MMM dd, HH:mm" v.createdAt
      unless (v.version == d.prompt.live)
        $ form_ [class_ "ms-auto", hxPost_ $ (urls.traces d.pid).llmPromptLivePost d.prompt.name, hxSwap_ "none", hxConfirm_ $ "Make version " <> show v.version <> " live? Applications get it on their next fetch."] do
          input_ [type_ "hidden", name_ "version", value_ $ show v.version]
          button_ [type_ "submit", class_ "btn btn-sm"] "Make live"
    div_ [class_ "flex flex-wrap gap-x-6 gap-y-1 text-xs text-textWeak"] $ case M.lookup (show v.version) d.uses of
      Nothing -> "No calls in this time range"
      Just u -> do
        a_ [class_ "text-textBrand hover:underline", href_ $ callsUrl u.version] $ toHtml $ countNoun u.calls "call"
        whenJust u.latency \ns -> stat_ (toText $ getDurationNSMS $ round ns) "average"
        whenJust u.cost \c -> stat_ (GenAI.formatUsd c) "per call"
        stat_ (show (round @Double @Int $ 100 * fromIntegral u.errors / fromIntegral (max 1 u.calls)) <> "%") "failed"
    disclosure_ [open_ "" | v.version `elem` [d.prompt.live, d.prompt.latest]] "text-xs text-textWeak" "Template"
      $ pre_ [class_ "mt-2 max-h-80 overflow-auto whitespace-pre-wrap break-words rounded-lg bg-fillWeaker p-3 text-xs text-textStrong"]
      $ toHtml v.template
  where
    live = find ((== d.prompt.live) . (.version)) d.versions
    callsUrl v = (urls.logExplorer d.pid).logExplorerGet (Just $ "attributes.gen_ai.prompt.name == " <> encodeText d.prompt.name <> " and attributes.gen_ai.prompt.version in (" <> encodeText v <> ", " <> encodeText ("v" <> v) <> ")") Nothing d.window.sinceQuery d.window.fromQuery d.window.toQuery Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing
    stat_ :: Text -> Html () -> Html ()
    stat_ n what = span_ $ strong_ [class_ "font-medium tabular-nums text-textStrong"] (toHtml n) >> " " >> what
