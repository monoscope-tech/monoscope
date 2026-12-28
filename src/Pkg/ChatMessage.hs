-- | One conversation turn as the agent stores and replays it. Investigation checkpoints and golden files hold this JSON.
module Pkg.ChatMessage (
  Role (..),
  Message (..),
  MessageData (..),
  ToolCall (..),
  ToolFunction (..),
  ChatHistory,
  defaultMessageData,
  toOpenAI,
  fromOpenAI,
) where

import Data.Aeson qualified as AE
import Data.Vector qualified as V
import Deriving.Aeson (CamelToSnake, CustomJSON (..), FieldLabelModifier, StripPrefix)
import OpenAI.V1.Chat.Completions qualified as OpenAIV1
import OpenAI.V1.ToolCall qualified as OpenAIV1
import Relude


data Role = System | User | Assistant | Tool
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data ToolFunction = ToolFunction {toolFunctionName :: Text, toolFunctionArguments :: Map Text AE.Value}
  deriving stock (Eq, Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "toolFunction", CamelToSnake]] ToolFunction


data ToolCall = ToolCall {toolCallId :: Text, toolCallType :: Text, toolCallFunction :: ToolFunction}
  deriving stock (Eq, Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "toolCall", CamelToSnake]] ToolCall


-- | A model's requested calls, or the one call a 'Tool' message answers.
newtype MessageData = MessageData {toolCalls :: Maybe [ToolCall]}
  deriving stock (Eq, Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via CustomJSON '[FieldLabelModifier '[CamelToSnake]] MessageData


-- |
-- >>> import Data.Aeson qualified as AE
-- >>> let stored = "{\"role\":\"Assistant\",\"content\":\"\",\"messageData\":{\"name\":null,\"images\":null,\"thinking\":null,\"tool_calls\":[{\"id\":\"c1\",\"type\":\"function\",\"function\":{\"name\":\"run_query\",\"arguments\":{\"limit\":10}}}]}}"
-- >>> let message = AE.eitherDecode @Message stored
-- >>> message
-- Right (Message {role = Assistant, content = "", messageData = MessageData {toolCalls = Just [ToolCall {toolCallId = "c1", toolCallType = "function", toolCallFunction = ToolFunction {toolFunctionName = "run_query", toolFunctionArguments = fromList [("limit",Number 10.0)]}}]}})
-- >>> (message >>= AE.eitherDecode . AE.encode) == message
-- True
-- >>> either (const False) (const True) $ AE.eitherDecode @Message "{\"role\":\"Critic\",\"content\":\"\",\"messageData\":{}}"
-- False
data Message = Message {role :: Role, content :: Text, messageData :: MessageData}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


type ChatHistory = NonEmpty Message


defaultMessageData :: MessageData
defaultMessageData = MessageData Nothing


toOpenAI :: Message -> OpenAIV1.Message (V.Vector OpenAIV1.Content)
toOpenAI Message{role, content, messageData = MessageData calls} = case role of
  System -> OpenAIV1.System{OpenAIV1.content = body, OpenAIV1.name = Nothing}
  User -> OpenAIV1.User{OpenAIV1.content = body, OpenAIV1.name = Nothing}
  Assistant -> OpenAIV1.Assistant{OpenAIV1.assistant_content = Just body, OpenAIV1.refusal = Nothing, OpenAIV1.name = Nothing, OpenAIV1.assistant_audio = Nothing, OpenAIV1.tool_calls = V.fromList . map call <$> calls}
  Tool -> OpenAIV1.Tool{OpenAIV1.content = body, OpenAIV1.tool_call_id = maybe "" (.toolCallId) $ viaNonEmpty head =<< calls}
  where
    body = V.singleton $ OpenAIV1.Text content
    call c = OpenAIV1.ToolCall_Function{OpenAIV1.id = c.toolCallId, OpenAIV1.function = OpenAIV1.Function{OpenAIV1.name = c.toolCallFunction.toolFunctionName, OpenAIV1.arguments = decodeUtf8 $ AE.encode c.toolCallFunction.toolFunctionArguments}}


-- | Arguments the model malformed become empty, so the tool itself reports what is missing.
fromOpenAI :: OpenAIV1.Message Text -> Message
fromOpenAI = \case
  OpenAIV1.System{OpenAIV1.content = c} -> Message System c defaultMessageData
  OpenAIV1.User{OpenAIV1.content = c} -> Message User c defaultMessageData
  OpenAIV1.Assistant{OpenAIV1.assistant_content = c, OpenAIV1.tool_calls = calls} -> Message Assistant (fold c) $ MessageData $ map call . V.toList <$> calls
  OpenAIV1.Tool{OpenAIV1.content = c, OpenAIV1.tool_call_id = i} -> Message Tool c $ MessageData $ Just [ToolCall i "function" $ ToolFunction "" mempty]
  where
    call OpenAIV1.ToolCall_Function{OpenAIV1.id = i, OpenAIV1.function = OpenAIV1.Function{OpenAIV1.name = n, OpenAIV1.arguments = args}} =
      ToolCall i "function" $ ToolFunction n $ fold $ AE.decodeStrictText args
