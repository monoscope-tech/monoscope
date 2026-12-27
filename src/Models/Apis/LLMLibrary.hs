-- | What a team keeps to improve its LLM features: datasets of test cases and versioned prompts.
module Models.Apis.LLMLibrary (
  Dataset (..),
  DatasetCase (..),
  datasets,
  datasetByName,
  datasetCases,
  saveCase,
  deleteCase,
  deleteDataset,
  maxCases,
  maxDatasetBytes,
  Prompt (..),
  PromptVersion (..),
  prompts,
  promptByName,
  promptVersions,
  savePromptVersion,
  setLiveVersion,
  deletePrompt,
  templateVariables,
  templateSlots,
) where

import Data.ByteString qualified as BS
import Data.Char (isAlphaNum)
import Data.Effectful.Hasql qualified as Hasql
import Data.Text qualified as T
import Data.Time (UTCTime)
import Effectful (Eff)
import Hasql.Interpolate qualified as HI
import Models.Ids qualified as Projects
import Pkg.DeriveUtils (UUIDId, rawSql)
import Relude
import System.Types (DB)


data Dataset = Dataset {id :: UUIDId "llm_dataset", name :: Text, cases :: Int64, updatedAt :: UTCTime}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


data DatasetCase = DatasetCase {id :: UUIDId "llm_dataset_case", name :: Text, input :: Text, expected :: Maybe Text, conversation :: Maybe Text, savedAt :: UTCTime}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


-- | All of a project's datasets, or @only@ the one of that name.
datasets :: DB es => Projects.ProjectId -> Maybe Text -> Eff es [Dataset]
datasets pid only =
  Hasql.interp
    [HI.sql| SELECT d.id, d.name, count(c.id), COALESCE(max(c.created_at), d.created_at)
      FROM apis.llm_datasets d LEFT JOIN apis.llm_dataset_cases c ON c.dataset_id = d.id
      WHERE d.project_id = #{pid} ^{named} GROUP BY d.id ORDER BY 4 DESC |]
  where
    named = foldMap (\n -> [HI.sql| AND d.name = #{n} |]) only


datasetByName :: DB es => Projects.ProjectId -> Text -> Eff es (Maybe Dataset)
datasetByName pid name = listToMaybe <$> datasets pid (Just name)


-- | Least recently saved first. Comparing two runs matches cases by name, so a name depends on its input alone: one
-- that is not the whole input ends in the input's hash, and deleting a case renames no other. @clip@
-- cuts the texts to that many characters, for a page that shows only their start.
datasetCases :: DB es => Maybe Int32 -> UUIDId "llm_dataset" -> Eff es [DatasetCase]
datasetCases clip did =
  Hasql.interp
    [HI.sql| SELECT id, CASE WHEN title = input THEN title ELSE title || ' (' || left(md5(input), 6) || ')' END,
        left(input, COALESCE(#{clip}::int, 2147483647)), left(expected, COALESCE(#{clip}::int, 2147483647)), conversation_key, created_at
      FROM (SELECT *, left(regexp_replace(btrim(input), '\s+', ' ', 'g'), 60) title FROM apis.llm_dataset_cases WHERE dataset_id = #{did}) titled
      ORDER BY created_at, id |]


maxCases :: Int64
maxCases = 1000


-- | An export holds a dataset's whole text in memory at once. Twice the largest OTLP request
-- accepted, and about 32 KB a case in a full dataset.
maxDatasetBytes :: Int64
maxDatasetBytes = 32 * 1024 * 1024


-- | Adds a case, creating the dataset on first use. The same input again corrects its expected answer,
-- even in a full dataset, which refuses a new input with False. So does a correction that would grow
-- the dataset past 'maxDatasetBytes'.
saveCase :: DB es => Projects.ProjectId -> Text -> Text -> Maybe Text -> Maybe Text -> Eff es Bool
saveCase pid dataset input expected conversation =
  (> 0)
    <$> Hasql.interpExecute
      [HI.sql| WITH d AS (INSERT INTO apis.llm_datasets (project_id, name) VALUES (#{pid}, #{dataset})
          ON CONFLICT (project_id, name) DO UPDATE SET name = EXCLUDED.name RETURNING id)
        INSERT INTO apis.llm_dataset_cases (dataset_id, input, expected, conversation_key) SELECT d.id, #{input}, #{expected}, #{conversation} FROM d
          CROSS JOIN LATERAL (SELECT count(*) AS cases, COALESCE(sum(^{size "c"}), 0) AS total FROM apis.llm_dataset_cases c WHERE c.dataset_id = d.id) held
          LEFT JOIN apis.llm_dataset_cases same ON same.dataset_id = d.id AND md5(same.input) = md5(#{input})
          WHERE (same.id IS NOT NULL OR held.cases < #{maxCases})
            AND held.total - ^{size "same"} + #{bytes} <= GREATEST(#{maxDatasetBytes}, held.total)
        ON CONFLICT (dataset_id, md5(input)) DO UPDATE SET expected = EXCLUDED.expected, created_at = now(), conversation_key = COALESCE(EXCLUDED.conversation_key, llm_dataset_cases.conversation_key) |]
  where
    bytes = fromIntegral @Int @Int64 $ sum $ map (BS.length . encodeUtf8) $ input : catMaybes [expected, conversation]
    size (rawSql -> t) = [HI.sql|(COALESCE(octet_length(^{t}.input), 0) + COALESCE(octet_length(^{t}.expected), 0) + COALESCE(octet_length(^{t}.conversation_key), 0))|]


deleteCase :: DB es => Projects.ProjectId -> UUIDId "llm_dataset_case" -> Eff es Bool
deleteCase pid cid = (> 0) <$> Hasql.interpExecute [HI.sql| DELETE FROM apis.llm_dataset_cases c USING apis.llm_datasets d WHERE c.id = #{cid} AND d.id = c.dataset_id AND d.project_id = #{pid} |]


deleteDataset :: DB es => Projects.ProjectId -> Text -> Eff es Bool
deleteDataset pid name = (> 0) <$> Hasql.interpExecute [HI.sql| DELETE FROM apis.llm_datasets WHERE project_id = #{pid} AND name = #{name} |]


data Prompt = Prompt {id :: UUIDId "llm_prompt", name :: Text, latest :: Int32, live :: Int32, updatedAt :: UTCTime}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


data PromptVersion = PromptVersion {version :: Int32, template :: Text, note :: Maybe Text, author :: Maybe Text, createdAt :: UTCTime}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


-- | All of a project's prompts, or @only@ the one of that name.
prompts :: DB es => Projects.ProjectId -> Maybe Text -> Eff es [Prompt]
prompts pid only =
  Hasql.interp
    [HI.sql| SELECT p.id, p.name, p.latest_version, p.live_version, v.created_at
      FROM apis.llm_prompts p JOIN apis.llm_prompt_versions v ON v.prompt_id = p.id AND v.version = p.latest_version
      WHERE p.project_id = #{pid} ^{named} ORDER BY 5 DESC |]
  where
    named = foldMap (\n -> [HI.sql| AND p.name = #{n} |]) only


promptByName :: DB es => Projects.ProjectId -> Text -> Eff es (Maybe Prompt)
promptByName pid name = listToMaybe <$> prompts pid (Just name)


-- | Newest first, or @only@ that version.
promptVersions :: DB es => UUIDId "llm_prompt" -> Maybe Int32 -> Eff es [PromptVersion]
promptVersions promptId only =
  Hasql.interp
    [HI.sql| SELECT v.version, v.template, v.note, NULLIF(btrim(u.first_name || ' ' || u.last_name), ''), v.created_at
      FROM apis.llm_prompt_versions v LEFT JOIN users.users u ON u.id = v.created_by WHERE v.prompt_id = #{promptId} ^{numbered} ORDER BY v.version DESC |]
  where
    numbered = foldMap (\n -> [HI.sql| AND v.version = #{n} |]) only


-- | Saves the next version and returns its number. Only a prompt's first version goes live by
-- itself. A prompt created again after 'deletePrompt' continues its numbering, so it starts with no usage.
savePromptVersion :: DB es => Projects.ProjectId -> Maybe Projects.UserId -> Text -> Text -> Maybe Text -> Eff es Int32
savePromptVersion pid author name template note =
  Hasql.interpScalar
    [HI.sql| WITH p AS (INSERT INTO apis.llm_prompts (project_id, name) VALUES (#{pid}, #{name})
        ON CONFLICT (project_id, name) DO UPDATE SET latest_version = llm_prompts.latest_version + 1,
          live_version = CASE WHEN EXISTS (SELECT 1 FROM apis.llm_prompt_versions v WHERE v.prompt_id = llm_prompts.id) THEN llm_prompts.live_version ELSE llm_prompts.latest_version + 1 END
        RETURNING id, latest_version)
      INSERT INTO apis.llm_prompt_versions (prompt_id, version, template, note, created_by) SELECT id, latest_version, #{template}, #{note}, #{author} FROM p RETURNING version |]


setLiveVersion :: DB es => Projects.ProjectId -> Text -> Int32 -> Eff es Bool
setLiveVersion pid name version =
  (> 0) <$> Hasql.interpExecute [HI.sql| UPDATE apis.llm_prompts p SET live_version = #{version} WHERE project_id = #{pid} AND name = #{name} AND EXISTS (SELECT 1 FROM apis.llm_prompt_versions v WHERE v.prompt_id = p.id AND v.version = #{version}) |]


-- | Removes every version, and so the prompt; its row stays behind as the version counter.
deletePrompt :: DB es => Projects.ProjectId -> Text -> Eff es Bool
deletePrompt pid name = (> 0) <$> Hasql.interpExecute [HI.sql| DELETE FROM apis.llm_prompt_versions v USING apis.llm_prompts p WHERE p.id = v.prompt_id AND p.project_id = #{pid} AND p.name = #{name} |]


-- | The @{{variables}}@ a template expects, in order of first use.
--
-- >>> templateVariables "Hi {{ name }}, about {{order_id}}: {{name}} {{}} {{ two words }} {{open"
-- ["name","order_id"]
templateVariables :: Text -> [Text]
templateVariables = ordNub . map snd . templateSlots


-- | Each place a variable goes, as the template spells it, and the variable's name.
--
-- >>> templateSlots "Hi {{ name }}: {{name}}"
-- [("{{ name }}","name"),("{{name}}","name")]
templateSlots :: Text -> [(Text, Text)]
templateSlots t = ordNub [("{{" <> inside <> "}}", v) | chunk <- drop 1 $ T.splitOn "{{" t, (inside, rest) <- [T.breakOn "}}" chunk], not (T.null rest), let v = T.strip inside, not (T.null v), T.all (\c -> isAlphaNum c || c `elem` ['_', '.', '-']) v]
