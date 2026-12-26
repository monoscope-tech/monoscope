-- | What the LLM pages read from telemetry, apart from the pages so 'System.Config.AuthContext' can cache it.
module Models.Telemetry.LLMTypes (Unit (..), Verdict (..), Score (..), Evaluation (..), Giver (..), LLMReads) where

import Data.Time (UTCTime)
import Hasql.Interpolate qualified as HI
import Relude


-- | A window's units, and its scores with the note when their cap cut them.
type LLMReads = ([Unit], ([Evaluation], Text))


-- | One trace's GenAI spans within an hour, aggregated in the store; a trace-less record (a log) is its own unit.
data Unit = Unit
  { unit :: Text
  , conversation :: Maybe Text
  , agent :: Maybe Text
  , model :: Maybe Text
  , user :: Maybe Text
  , service :: Maybe Text
  , started :: UTCTime
  , lastSeen :: UTCTime
  , endUs :: Int64
  , llmCalls :: Int64
  , toolCalls :: Int64
  , agentRuns :: Int64
  , tokens :: Double
  , cost :: Maybe Double
  , errors :: Int64
  , toolErrors :: Int64
  , modelErrors :: Int64
  , truncated :: Int64
  , filtered :: Int64
  , repeats :: Int64
  , maxInput :: Maybe Double
  , firstPreview :: Maybe Text
  , firstTool :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


-- | One trace's hours as one unit. Repeats are summed per hour, so a tool call repeated across an
-- hour boundary goes uncounted.
instance Semigroup Unit where
  a <> b =
    Unit
      { unit = a.unit
      , conversation = max a.conversation b.conversation
      , agent = max a.agent b.agent
      , model = max a.model b.model
      , user = max a.user b.user
      , service = max a.service b.service
      , started = min a.started b.started
      , lastSeen = max a.lastSeen b.lastSeen
      , endUs = max a.endUs b.endUs
      , llmCalls = a.llmCalls + b.llmCalls
      , toolCalls = a.toolCalls + b.toolCalls
      , agentRuns = a.agentRuns + b.agentRuns
      , tokens = a.tokens + b.tokens
      , cost = both (+) a.cost b.cost
      , errors = a.errors + b.errors
      , toolErrors = a.toolErrors + b.toolErrors
      , modelErrors = a.modelErrors + b.modelErrors
      , truncated = a.truncated + b.truncated
      , filtered = a.filtered + b.filtered
      , repeats = a.repeats + b.repeats
      , maxInput = max a.maxInput b.maxInput
      , firstPreview = both min a.firstPreview b.firstPreview
      , firstTool = both min a.firstTool b.firstTool
      }
    where
      both f x y = liftA2 f x y <|> x <|> y


data Verdict = Passed | Failed | Measured Double | Labelled Text | Errored
  deriving stock (Eq, Show)


data Score = Score {name :: Text, verdict :: Verdict, reason :: Maybe Text}
  deriving stock (Eq, Show)


-- | A score event with what it judged: a step (its parent span), a trace, or a conversation.
data Evaluation = Evaluation
  { score :: Score
  , at :: UTCTime
  , traceId :: Text
  , parentId :: Maybe Text
  , conversation :: Maybe Text
  , target :: Maybe Text
  , giver :: Giver
  }
  deriving stock (Show)


-- | Who gave a score: an evaluator the customer runs, one of the project's judges, or a member.
data Giver = Evaluator | Judge | Member Text
  deriving stock (Eq, Ord, Show)
