{-# LANGUAGE StrictData #-}

module Pkg.Drain (
  DrainTree (..),
  DrainResult (..),
  emptyDrainTree,
  updateTreeWithLog,
  buildDrainTree,
  buildDrainBatch,
  generateDrainTokens,
  generateSummaryDrainTokens,
  tokenizeForDrain,
  getAllLogGroups,
  normalizePlaceholder,
  normalizePlaceholders,
  drainPlaceholders,
  stripMetadataBlobs,

  -- * Pattern merging
  assignToCentroids,
  autoMergeThreshold,
  ambiguousThreshold,
  GroupVerdict (..),
  isPlaceholderToken,
  jaccardMergeThreshold,
  mergeByJaccard,
  logCanMerge,
  errorCanMerge,
  verifyMergeDecision,
  normalizeErrorForEmbedding,
) where

import Control.Lens ((+~), (<>~))
import Control.Monad.ST (runST)
import Data.Aeson qualified as AE
import Data.Char (isSpace)
import Data.Generics.Product.Fields (field)
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.Display (Display)
import Data.Time.Clock (UTCTime)
import Data.Vector qualified as V
import Data.Vector.Mutable qualified as VM
import Data.Vector.Unboxed qualified as VU
import Pkg.DeriveUtils (WrappedEnumSC (..), escapeRegex)
import Pkg.ErrorFingerprint qualified as EF
import Relude
import Text.Regex.TDFA ((=~))
import Utils (replaceAllFormats)


maxLogIdSamples :: Int
maxLogIdSamples = 500


-- | Drain tuning. These three values define pattern identity (which logs land in
-- which leaf cluster and how templates wildcard) — changing any of them changes
-- what every template hashes to.
similarityThreshold :: Double
similarityThreshold = 0.7


maxLogGroups :: Int
maxLogGroups = 1000


wildcardToken :: Text
wildcardToken = "<*>"


newtype GroupId = GroupId Int
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)


data LogGroup = LogGroup
  { groupId :: GroupId
  , template :: V.Vector Text
  , templateStr :: Text
  , exampleLog :: Text
  , logIds :: V.Vector Text
  , frequency :: Int
  , firstSeen :: UTCTime
  , lastSeen :: UTCTime
  }
  deriving (Generic, Show)
  deriving anyclass (NFData)


data DrainLevelTwo = DrainLevelTwo
  { firstToken :: Text -- The first token used for grouping
  , logGroups :: V.Vector LogGroup -- Leaf clusters
  }
  deriving (Generic, Show)
  deriving anyclass (NFData)


data DrainLevelOne = DrainLevelOne
  { tokenCount :: Int
  , nodes :: V.Vector DrainLevelTwo
  }
  deriving (Generic, Show)
  deriving anyclass (NFData)


-- Level 0: Root of the DRAIN tree
data DrainTree = DrainTree
  { children :: V.Vector DrainLevelOne
  , totalLogs :: Int
  , totalPatterns :: Int
  }
  deriving (Generic, Show)
  deriving anyclass (NFData)


emptyDrainTree :: DrainTree
emptyDrainTree = DrainTree{children = V.empty, totalLogs = 0, totalPatterns = 0}


templateText :: V.Vector Text -> Text
templateText = unwords . V.toList


createLogGroup :: GroupId -> Bool -> V.Vector Text -> Text -> Text -> Maybe Text -> UTCTime -> LogGroup
createLogGroup groupId trackIds templateTokens templateString logId sampleContent now =
  LogGroup
    { groupId
    , template = templateTokens
    , templateStr = templateString
    , logIds = if trackIds then V.singleton logId else V.empty
    , exampleLog = fromMaybe templateString sampleContent
    , frequency = 1
    , firstSeen = now
    , lastSeen = now
    }


-- Pattern similarity calculation
calculateSimilarity :: V.Vector Text -> V.Vector Text -> Double
calculateSimilarity tokens1 tokens2
  | V.length tokens1 /= V.length tokens2 = 0.0
  | V.null tokens1 = 1.0
  | otherwise =
      let matches = V.length $ V.filter Relude.id $ V.zipWith (==) tokens1 tokens2
          total = V.length tokens1
       in fromIntegral matches / fromIntegral total


-- | A matched group's template can change; an eviction must finish its batch
-- membership before the replacement starts collecting events.
data GroupChange = NewGroup | MatchedGroup | EvictedGroup LogGroup


updateTreeWithLogM :: Bool -> DrainTree -> Int -> Text -> V.Vector Text -> Text -> Maybe Text -> UTCTime -> (DrainTree, GroupChange, LogGroup)
updateTreeWithLogM trackIds tree tokenCount' firstToken tokensVec logId sampleContent now =
  let (updatedChildren, change, group') = updateOrCreateLevelOne (GroupId $ totalPatterns tree) trackIds (children tree) tokenCount' firstToken tokensVec logId sampleContent now
      newTotalPatterns = case change of MatchedGroup -> totalPatterns tree; _ -> totalPatterns tree + 1
   in (tree{children = updatedChildren, totalLogs = totalLogs tree + 1, totalPatterns = newTotalPatterns}, change, group')


updateTreeWithLog :: DrainTree -> Int -> Text -> V.Vector Text -> Text -> Maybe Text -> UTCTime -> DrainTree
updateTreeWithLog tree tc ft tv lid sc now = let (updated, _, _) = updateTreeWithLogM True tree tc ft tv lid sc now in updated


updateOrCreateLevelOne :: GroupId -> Bool -> V.Vector DrainLevelOne -> Int -> Text -> V.Vector Text -> Text -> Maybe Text -> UTCTime -> (V.Vector DrainLevelOne, GroupChange, LogGroup)
updateOrCreateLevelOne newId trackIds levelOnes targetCount firstToken tokensVec logId sampleContent now =
  case V.findIndex (\level -> tokenCount level == targetCount) levelOnes of
    Just index ->
      let existing = levelOnes V.! index
          (updatedChildren, change, group') = updateOrCreateLevelTwo newId trackIds (nodes existing) firstToken tokensVec logId sampleContent now
       in (levelOnes V.// [(index, existing{nodes = updatedChildren})], change, group')
    Nothing -> (V.cons (DrainLevelOne{tokenCount = targetCount, nodes = V.singleton (DrainLevelTwo{firstToken, logGroups = V.singleton newGroup})}) levelOnes, NewGroup, newGroup)
  where
    newGroup = createLogGroup newId trackIds tokensVec (templateText tokensVec) logId sampleContent now


updateOrCreateLevelTwo :: GroupId -> Bool -> V.Vector DrainLevelTwo -> Text -> V.Vector Text -> Text -> Maybe Text -> UTCTime -> (V.Vector DrainLevelTwo, GroupChange, LogGroup)
updateOrCreateLevelTwo newId trackIds levelTwos targetToken tokensVec logId sampleContent now =
  case V.findIndex (\level -> firstToken level == targetToken) levelTwos of
    Just index ->
      let existing = levelTwos V.! index
          (updatedLogGroups, change, group') = updateOrCreateLogGroup newId trackIds (logGroups existing) tokensVec logId sampleContent now
       in (levelTwos V.// [(index, existing{logGroups = updatedLogGroups})], change, group')
    Nothing -> (V.cons (DrainLevelTwo{firstToken = targetToken, logGroups = V.singleton newGroup}) levelTwos, NewGroup, newGroup)
  where
    newGroup = createLogGroup newId trackIds tokensVec (templateText tokensVec) logId sampleContent now


-- | Only called when V.length logGroups >= maxLogGroups (> 0)
leastRecentlyUsedIndex :: V.Vector LogGroup -> Int
leastRecentlyUsedIndex = V.minIndexBy (comparing lastSeen)


updateOrCreateLogGroup :: GroupId -> Bool -> V.Vector LogGroup -> V.Vector Text -> Text -> Maybe Text -> UTCTime -> (V.Vector LogGroup, GroupChange, LogGroup)
updateOrCreateLogGroup newId trackIds lgs tokensVec logId sampleContent now =
  case findBestMatch lgs tokensVec of
    Just (index, bestGroup) ->
      let updatedTemplate = mergeTemplates (template bestGroup) tokensVec
          updatedGroup = updateLogGroupWithTemplate trackIds bestGroup updatedTemplate logId sampleContent now
       in (lgs V.// [(index, updatedGroup)], MatchedGroup, updatedGroup)
    Nothing ->
      let newGroup = createLogGroup newId trackIds tokensVec (templateText tokensVec) logId sampleContent now
       in if V.length lgs >= maxLogGroups
            then let index = leastRecentlyUsedIndex lgs in (lgs V.// [(index, newGroup)], EvictedGroup (lgs V.! index), newGroup)
            else (V.cons newGroup lgs, NewGroup, newGroup)


findBestMatch :: V.Vector LogGroup -> V.Vector Text -> Maybe (Int, LogGroup)
findBestMatch logGroups tokensVec =
  let similarities = V.map (\(idx, grp) -> (idx, grp, calculateSimilarity (template grp) tokensVec)) (V.indexed logGroups)
      validMatches = V.filter (\(_, _, sim) -> sim >= similarityThreshold) similarities
   in if V.null validMatches
        then Nothing
        else
          let (bestIdx, bestGroup, _) = V.maximumBy (comparing (\(_, _, s) -> s)) validMatches
           in Just (bestIdx, bestGroup)


mergeTemplates :: V.Vector Text -> V.Vector Text -> V.Vector Text
mergeTemplates = V.zipWith \t1 t2 -> if t1 == t2 then t1 else wildcardToken


-- Update log group with new template and log information
updateLogGroupWithTemplate :: Bool -> LogGroup -> V.Vector Text -> Text -> Maybe Text -> UTCTime -> LogGroup
updateLogGroupWithTemplate trackIds group' newTemplate logId sampleContent now =
  group'
    { template = newTemplate
    , templateStr = templateText newTemplate
    , exampleLog = fromMaybe group'.exampleLog sampleContent
    , logIds = if trackIds && V.length group'.logIds < maxLogIdSamples then V.cons logId group'.logIds else group'.logIds
    , frequency = group'.frequency + 1
    , lastSeen = now
    }


data DrainResult = DrainResult
  { exampleLog :: Text
  , templateStr :: Text
  , templateTokens :: V.Vector Text
  , logIds :: V.Vector Text
  , frequency :: Int
  }
  deriving stock (Generic, Show)
  deriving anyclass (NFData)


getAllLogGroups :: DrainTree -> V.Vector DrainResult
getAllLogGroups = V.map logGroupResult . allLogGroups


allLogGroups :: DrainTree -> V.Vector LogGroup
allLogGroups = V.concatMap logGroups . V.concatMap nodes . children


logGroupResult :: LogGroup -> DrainResult
logGroupResult LogGroup{exampleLog, templateStr, logIds, template, frequency} = DrainResult{templateTokens = template, ..}


looksLikeJson :: T.Text -> Bool
looksLikeJson t =
  ("{\"" `T.isPrefixOf` t && "}" `T.isSuffixOf` t)
    || ("[" `T.isPrefixOf` t && "]" `T.isSuffixOf` t)


tokenizeJsonLike :: T.Text -> [T.Text]
tokenizeJsonLike txt
  | T.null txt = []
  | otherwise = go txt
  where
    go t
      | T.null t = []
      | T.head t `elem` (['{', '}', '[', ']', ',', ':'] :: String) =
          let c = one (T.head t)
           in c : go (T.tail t)
      | T.head t == '"' =
          let (quoted, rest) = T.breakOn "\"" (T.tail t)
              token = "\"" <> quoted <> "\"" -- include the quotes
           in token : go (T.drop 1 rest)
      | isSpace (T.head t) =
          go (T.dropWhile isSpace t)
      | otherwise =
          let (chunk, rest) = T.span (\c -> not (isSpace c) && notElem c (['{', '}', '[', ']', ',', ':'] :: String)) t
           in chunk : go rest


-- | Known typed placeholders produced by 'replaceAllFormats'. Normalized to @\<*\>@
-- before Drain tokenization so patterns differing only in placeholder type
-- (e.g. @{uuid}@ vs @{integer}@) route to the same Drain tree branch.
drainPlaceholders :: S.Set Text
drainPlaceholders =
  S.fromList
    [ "{integer}"
    , "{float}"
    , "{hex}"
    , "{uuid}"
    , "{ipv4}"
    , "{port}"
    , "{email}"
    , "{jwt}"
    , "{ssn}"
    , "{sha256}"
    , "{sha1}"
    , "{md5}"
    , "{YYYY-MM-DD}"
    , "{YYYY-MM-DD HH:MM:SS}"
    , "{YYYY-MM-DDThh:mm:ss.sTZD}"
    , "{HH:MM:SS}"
    , "{HH:MM:SS.mmm}"
    , "{Mon DD, YYYY}"
    , "{DD-Mon-YYYY}"
    ]


-- | Replace a known Drain placeholder with @\<*\>@, pass other tokens through.
--
-- >>> normalizePlaceholder "{uuid}"
-- "<*>"
--
-- >>> normalizePlaceholder "{integer}"
-- "<*>"
--
-- >>> normalizePlaceholder "<*>"
-- "<*>"
--
-- >>> normalizePlaceholder "hello"
-- "hello"
--
-- >>> normalizePlaceholder "{\"context\":\"Nest\"}"
-- "{\"context\":\"Nest\"}"
normalizePlaceholder :: Text -> Text
normalizePlaceholder t = if S.member t drainPlaceholders then "<*>" else t


-- | Word-wise placeholder normalization. Shared with the embedding and
-- merge-verification paths so a template and its embedding text can never
-- disagree about what a placeholder is. Only the closed 'drainPlaceholders' set
-- collapses; JSON blobs and braced URL segments survive verbatim.
--
-- >>> normalizePlaceholders "user {uuid} logged in from {ipv4}"
-- "user <*> logged in from <*>"
--
-- >>> normalizePlaceholders "user <*> logged in from <*>"
-- "user <*> logged in from <*>"
--
-- >>> normalizePlaceholders "{\"context\":\"NestApplication\"}"
-- "{\"context\":\"NestApplication\"}"
--
-- >>> normalizePlaceholders "error {/payments} not found"
-- "error {/payments} not found"
normalizePlaceholders :: Text -> Text
normalizePlaceholders = unwords . map normalizePlaceholder . words


-- | 'replaceAllFormats' then 'tokenizeForDrain'.
--
-- >>> import Data.Vector qualified as V
-- >>> V.toList $ generateDrainTokens "User c73bcdcc-2669-4bf6-81d3-e4ae73fb11fd not found"
-- ["User","<*>","not","found"]
generateDrainTokens :: T.Text -> V.Vector T.Text
generateDrainTokens = tokenizeForDrain . replaceAllFormats


-- | Tokenize already-normalized text for Drain without re-running replaceAllFormats.
--
-- JSON-ish lines take the structural tokenizer, so punctuation becomes its own token:
--
-- >>> import Data.Vector qualified as V
-- >>> V.toList $ tokenizeForDrain "{\"msg\":\"ok\"}"
-- ["{","\"msg\"",":","\"ok\"","}"]
tokenizeForDrain :: T.Text -> V.Vector T.Text
tokenizeForDrain content =
  V.map normalizePlaceholder
    $ if looksLikeJson content
      then V.fromList (tokenizeJsonLike content)
      else V.fromList $ words content


-- | Strip metadata blob segments (resource/attributes JSON) from summary text.
-- Metadata values can span multiple whitespace-separated tokens (e.g. JSON with
-- spaces in string values), causing per-request variation in Drain patterns when
-- high-cardinality fields like @span_id@ leak into the template.
--
-- >>> stripMetadataBlobs "method;bold⇒GET attributes;text-textWeak⇒{\"ctx\":\"auto settlement\",\"id\":\"abc\"} INFO"
-- "method;bold\8658GET INFO"
--
-- >>> stripMetadataBlobs "no metadata here"
-- "no metadata here"
stripMetadataBlobs :: T.Text -> T.Text
stripMetadataBlobs t = foldl' stripOne t metaPrefixes
  where
    metaPrefixes = ["resource;text-textWeak\8658", "attributes;text-textWeak\8658"]
    stripOne txt prefix = case T.breakOn prefix txt of
      (_, rest) | T.null rest -> txt
      (before, match) ->
        let remaining = dropJsonValue $ T.drop (T.length prefix) match
         in stripOne (unwords $ filter (not . T.null) [T.stripEnd before, T.stripStart remaining]) prefix
    dropJsonValue txt = case T.uncons txt of
      Just ('{', _) -> scanBraces 0 txt
      Just ('[', _) -> scanBraces 0 txt
      _ -> T.dropWhile (not . isSpace) txt
    scanBraces depth txt = case T.uncons txt of
      Nothing -> ""
      Just (c, rest)
        | c == '{' || c == '[' -> scanBraces (depth + 1) rest
        | (c == '}' || c == ']') && depth <= 1 -> rest
        | c == '}' || c == ']' -> scanBraces (depth - 1) rest
        | c == '"' -> scanBraces depth (skipStr rest)
        | otherwise -> scanBraces depth rest
    skipStr txt = case T.uncons txt of
      Nothing -> ""
      Just ('\\', rest) -> skipStr (T.drop 1 rest)
      Just ('"', rest) -> rest
      Just (_, rest) -> skipStr rest


-- | Markup-aware tokenizer for summary fields that preserves @field;style⇒value@ format.
-- Strips resource/attributes metadata blobs (high-cardinality JSON that spans multiple
-- words) before tokenization, then normalizes markup values.
--
-- >>> import Data.Vector qualified as V
-- >>> V.toList $ generateSummaryDrainTokens "status_code;badge-2xx⇒200"
-- ["status_code;badge-2xx\8658<*>"]
--
-- >>> V.toList $ generateSummaryDrainTokens "user logged in at 192.168.1.1"
-- ["user","logged","in","at","<*>"]
--
-- >>> V.toList $ generateSummaryDrainTokens "method;bold⇒GET path;code⇒/api/users/123 status_code;badge-2xx⇒200"
-- ["method;bold\8658GET","path;code\8658/api/users/{integer}","status_code;badge-2xx\8658<*>"]
--
-- >>> V.toList $ generateSummaryDrainTokens "method;bold⇒GET resource;text-textWeak⇒{\"container\":{\"id\":\"abc\"}} INFO started"
-- ["method;bold\8658GET","INFO","started"]
--
-- >>> V.toList $ generateSummaryDrainTokens "severity_text;badge-error⇒ERROR msg attributes;text-textWeak⇒{\"ctx\":\"auto settlement\",\"span_id\":\"abc\"}"
-- ["severity_text;badge-error\8658ERROR","msg"]
--
-- A duration's unit is dropped, so one span at 900 µs and 1.2 ms stays one pattern:
--
-- >>> map (V.toList . generateSummaryDrainTokens) ["span_name;x⇒job duration;n⇒900.0 µs", "span_name;x⇒job duration;n⇒1.2 ms"]
-- [["span_name;x\8658job","duration;n\8658<*>"],["span_name;x\8658job","duration;n\8658<*>"]]
generateSummaryDrainTokens :: T.Text -> V.Vector T.Text
generateSummaryDrainTokens content =
  V.fromList $ dropUnits $ map normalizeMarkupToken $ words $ stripMetadataBlobs content
  where
    dropUnits (v : u : rest) | "\8658<*>" `T.isSuffixOf` v, u `elem` ["ns", "µs", "ms", "s", "min", "h", "d"] = v : dropUnits rest
    dropUnits (t : rest) = t : dropUnits rest
    dropUnits [] = []
    normalizeMarkupToken tok = case T.breakOn "\8658" tok of
      (prefix, rest)
        | Just val <- T.stripPrefix "\8658" rest -> prefix <> "\8658" <> normalizePlaceholders (replaceAllFormats val)
        | otherwise -> normalizePlaceholders (replaceAllFormats tok)


-- | Fold items into a DrainTree using a custom tokenizer. Tracks logIds in tree for later retrieval.
buildDrainTree :: (a -> V.Vector T.Text) -> (a -> Text) -> (a -> Maybe Text) -> DrainTree -> V.Vector a -> UTCTime -> DrainTree
buildDrainTree tokenize logId sampleContent initial items now =
  V.foldl'
    ( \tree item ->
        let tokens = tokenize item
         in if V.null tokens then tree else updateTreeWithLog tree (V.length tokens) (V.head tokens) tokens (logId item) (sampleContent item) now
    )
    initial
    items


-- | Batch results carry all event IDs (not the tree's capped diagnostic sample)
-- and batch-only frequencies. Untouched templates remain with zero frequency so
-- downstream merging can retain the established representative. Evicted groups
-- are also emitted, ensuring every event can be tagged with a persisted pattern.
buildDrainBatch :: (a -> V.Vector T.Text) -> (a -> Text) -> (a -> Maybe Text) -> DrainTree -> V.Vector a -> UTCTime -> (DrainTree, V.Vector DrainResult)
buildDrainBatch tokenize logId sampleContent initial items now =
  let (!tree, members, evicted) = V.foldl' step (initial, Map.empty, []) items
      active = V.map (\group' -> withMembers (Map.findWithDefault Seq.empty group'.groupId members) (logGroupResult group')) (allLogGroups tree)
   in (tree, active <> V.fromList (reverse evicted))
  where
    withMembers :: Seq.Seq Text -> DrainResult -> DrainResult
    withMembers ids dp = dp{logIds = V.fromList $ toList ids, frequency = Seq.length ids}
    step (!tree, members, evicted) item =
      let tokens = tokenize item
          lid = logId item
       in if V.null tokens
            then (tree, members, evicted)
            else
              let (tree', change, group') = updateTreeWithLogM False tree (V.length tokens) (V.head tokens) tokens lid (sampleContent item) now
                  (members', evicted') = case change of
                    NewGroup -> (members, evicted)
                    MatchedGroup -> (members, evicted)
                    EvictedGroup old ->
                      (Map.delete old.groupId members, withMembers (Map.findWithDefault Seq.empty old.groupId members) (logGroupResult old) : evicted)
                  next = if T.null lid then members' else Map.insertWith (flip (<>)) group'.groupId (one lid) members'
               in (tree', next, evicted')


-- $setup
-- >>> import Data.Text.Display (display)


autoMergeThreshold :: Float
autoMergeThreshold = 0.95


ambiguousThreshold :: Float
ambiguousThreshold = 0.75


-- | Assign new patterns to existing centroids based on cosine similarity.
-- Returns (auto-merge assignments, ambiguous pairs needing LLM judge).
-- Patterns below ambiguousThreshold remain standalone (not returned).
-- Pre-computes centroid norms and uses unboxed vectors for O(n*m) with low constant factor.
-- Stored centroids dominate memory; newly fetched embeddings are bounded to 500 per job.
--
-- >>> assignToCentroids [("c1", VU.fromList [1,0,0])] [("n1", [1,0,0])]
-- ([("n1","c1")],[])
--
-- >>> assignToCentroids [("c1", VU.fromList [1,0,0])] [("n1", [0,1,0])]
-- ([],[])
--
-- Equal scores keep the last centroid, including scores tied by rounding.
-- >>> assignToCentroids [("first", VU.fromList [1,0]), ("last", VU.fromList [1,0])] [("new", [1,0])]
-- ([("new","last")],[])
--
-- >>> assignToCentroids [("zero", VU.fromList [0,0]), ("short", VU.fromList [1])] [("new", [1,0])]
-- ([],[])
--
-- >>> assignToCentroids [("c", VU.fromList [1,0])] [("new", [0.8,0.6])]
-- ([],[("new","c")])
assignToCentroids :: [(a, VU.Vector Float)] -> [(a, [Float])] -> ([(a, a)], [(a, a)])
assignToCentroids centroids = foldl' classify ([], [])
  where
    centroidsU = map (\(cid, v) -> (cid, v, vecNorm v)) centroids
    classify (merges, ambiguous) (newId, newEmb) =
      let v = VU.fromList newEmb
          newNormed = (v, vecNorm v)
       in case bestMatch newNormed centroidsU of
            Just (centId, sim)
              | sim >= autoMergeThreshold -> ((newId, centId) : merges, ambiguous)
              | sim >= ambiguousThreshold -> (merges, (newId, centId) : ambiguous)
            _ -> (merges, ambiguous)
    bestMatch newNormed = foldl' choose Nothing
      where
        choose best (cid, cemb, cnorm)
          | sim >= ambiguousThreshold = case best of
              Just (_, bestSim) | sim < bestSim -> best
              _ -> Just (cid, sim)
          | otherwise = best
          where
            sim = cosineSimWithNorms newNormed (cemb, cnorm)
    vecNorm v = sqrt $ VU.sum $ VU.map (^ (2 :: Int)) v
    -- Cosine similarity using pre-computed norms for both vectors, rounded to 2dp.
    cosineSimWithNorms (xs, normA) (ys, normB)
      | VU.null xs || VU.length xs /= VU.length ys = 0.0
      | normA == 0 || normB == 0 = 0.0
      | otherwise = fromIntegral (round (dotP / (normA * normB) * 100 :: Float) :: Int) / 100
      where
        -- Strict accumulation without intermediate stream steps; lengths are equal (checked above).
        dotP = go 0 0
        go !i !acc
          | i == VU.length xs = acc
          | otherwise = go (i + 1) (acc + (xs VU.! i) * (ys VU.! i))


-- | A group-review verdict. Renders to the exact strings stored in
-- @apis.endpoint_group_reviews.verdict@, so 'display' is the persistence encoding.
data GroupVerdict = Param | Routes | Mixed
  deriving stock (Eq, Generic, Read, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON, Display) via WrappedEnumSC 'Nothing "" GroupVerdict


-- | Token considered a placeholder (excluded from Jaccard comparison).
-- Matches any `{…}` token broadly — suitable for Jaccard where any braced token is a placeholder.
--
-- >>> isPlaceholderToken "<*>"
-- True
--
-- >>> isPlaceholderToken "{integer}"
-- True
--
-- >>> isPlaceholderToken "INFO"
-- False
isPlaceholderToken :: Text -> Bool
isPlaceholderToken t = t == "<*>" || (T.isPrefixOf "{" t && T.isSuffixOf "}" t)


-- | Extract non-placeholder content tokens as a Set (for reuse in hot loops).
contentTokens :: Text -> S.Set Text
contentTokens = S.fromList . filter (not . isPlaceholderToken) . words


-- | Jaccard similarity on pre-computed token sets. Count common tokens without
-- allocating an intersection tree for every candidate pair.
--
-- Exhaustive small-set comparison with the set-algebra definition:
--
-- >>> import Data.List (subsequences)
-- >>> let sets = map S.fromList (subsequences (["a", "b", "c", "d"] :: [Text]))
-- >>> let reference a b = if S.null (S.union a b) then 1 else fromIntegral (S.size (S.intersection a b)) / fromIntegral (S.size (S.union a b))
-- >>> and [jaccardOnSets a b == reference a b | a <- sets, b <- sets]
-- True
jaccardOnSets :: S.Set Text -> S.Set Text -> Double
jaccardOnSets tokA tokB =
  let (smaller, larger) = if S.size tokA <= S.size tokB then (tokA, tokB) else (tokB, tokA)
      inter = S.foldl' (\count token -> if S.member token larger then count + 1 else count) 0 smaller
      -- Cardinality needs no union tree: |A union B| = |A| + |B| - |A intersect B|.
      union_ = S.size tokA + S.size tokB - inter
   in if union_ == 0 then 1.0 else fromIntegral inter / fromIntegral union_


jaccardMergeThreshold :: Double
jaccardMergeThreshold = 0.90


-- | Merge Drain results by Jaccard similarity of non-placeholder tokens.
-- Keeps the first match's templateStr; combines frequencies.
-- Size-pruned: skips pairs where min(|A|,|B|)/max(|A|,|B|) < threshold
-- (necessary condition for Jaccard ≥ threshold), avoiding most comparisons.
mergeByJaccard :: Double -> V.Vector DrainResult -> V.Vector DrainResult
mergeByJaccard threshold results = runST $ do
  candidates <- VM.new (V.length results)
  let add !used x = do
        let xToks = contentTokens x.templateStr
            xLen = S.size xToks
            scan !idx
              | idx == used = do
                  VM.write candidates used (x, xToks, xLen)
                  pure (used + 1)
              | otherwise = do
                  (a, aToks, aLen) <- VM.read candidates idx
                  let lo = min aLen xLen; hi = max aLen xLen
                  if lo > 0 && fromIntegral lo / fromIntegral hi >= threshold && jaccardOnSets aToks xToks >= threshold
                    then do
                      VM.write candidates idx (a & field @"frequency" +~ x.frequency & field @"logIds" <>~ x.logIds, aToks, aLen)
                      pure used
                    else scan (idx + 1)
        scan 0
  used <- V.foldM' add 0 results
  V.generateM used $ fmap (\(result, _, _) -> result) . VM.read candidates


-- | Split "ErrorType: message" into (errorType, message). Returns ("", full) if no ": " separator.
splitErrorType :: Text -> (Text, Text)
splitErrorType t = case T.breakOn ": " t of
  (et, rest) | not (T.null rest) -> (et, T.drop 2 rest)
  _ -> ("", t)


-- | Pre-filter gate: patterns must share at least one meaningful non-placeholder token
-- (or both have none). Excludes log levels, common prepositions, and single-char punctuation.
--
-- >>> logCanMerge "INFO user <*> logged in" "INFO user <*> signed in"
-- True
--
-- >>> logCanMerge "middleware <*> GET <*>" "payment <*> processed <*>"
-- False
--
-- >>> logCanMerge "<*> <*> <*>" "<*> <*>"
-- True
logCanMerge :: Text -> Text -> Bool
logCanMerge = shares `on` meaningful
  where
    shares a b = (S.null a && S.null b) || not (S.disjoint a b)
    meaningful = S.filter (\t -> not (S.member (T.toLower t) trivialTokens) && T.length t > 1) . contentTokens
    trivialTokens = S.fromList $ words "info warn error debug trace fatal exception failed invalid null undefined the a an in on at to for of from with by is was - -- -> = == : :: |"


-- | AdaParser-inspired post-merge verification. Converts templateA to a regex and checks
-- if sampleLogB matches it. Catches nonsensical LLM merge decisions.
--
-- >>> verifyMergeDecision "user <*> logged in from <*>" "user alice logged in from 10.0.0.1"
-- True
--
-- >>> verifyMergeDecision "user <*> logged in" "payment processed for order 123"
-- False
--
-- >>> verifyMergeDecision "GET /api/<*>/users" "GET /api/v2/users"
-- True
--
-- >>> verifyMergeDecision "error in <*> module" "error in auth module"
-- True
verifyMergeDecision :: Text -> Text -> Bool
verifyMergeDecision template sampleLog = (toString sampleLog :: String) =~ (toString regexPattern :: String)
  where
    regexPattern = "^" <> T.intercalate ".+" (map escapeRegex $ T.splitOn "<*>" expanded) <> "$"
    expanded = normalizePlaceholders template


-- | Normalize an error pattern for embedding. Splits on ": " to separate the
-- error type from the message, applies normalizeMessage to the message part
-- (replacing UUIDs, IPs, timestamps, numbers with placeholders), keeps error type verbatim.
--
-- >>> normalizeErrorForEmbedding "TypeError: Cannot read property of user c73bcdcc-2669-4bf6-81d3-e4ae73fb11fd"
-- "TypeError: Cannot read property of user {uuid}"
--
-- >>> normalizeErrorForEmbedding "Connection refused to 192.168.1.100:5432"
-- "Connection refused to {ipv4}{port}"
--
-- >>> normalizeErrorForEmbedding "NullPointerException: value at index 42"
-- "NullPointerException: value at index {integer}"
normalizeErrorForEmbedding :: Text -> Text
normalizeErrorForEmbedding txt =
  let (errType, msg) = splitErrorType txt
   in if T.null errType then EF.normalizeMessage txt else errType <> ": " <> EF.normalizeMessage msg


-- | Pre-filter gate for error pattern merging. Candidates must either share the
-- same error type OR share a meaningful non-placeholder token in the message.
--
-- >>> errorCanMerge "TypeError: Cannot read x" "TypeError: Cannot read y"
-- True
--
-- >>> errorCanMerge "TypeError: Cannot read x" "ValueError: invalid input"
-- False
--
-- >>> errorCanMerge "Connection refused to host" "Connection refused to server"
-- True
--
-- >>> errorCanMerge "NullPointerException: foo" "TimeoutError: bar"
-- False
errorCanMerge :: Text -> Text -> Bool
errorCanMerge a b =
  let (typeA, msgA) = splitErrorType a
      (typeB, msgB) = splitErrorType b
   in (not (T.null typeA) && typeA == typeB) || logCanMerge msgA msgB
