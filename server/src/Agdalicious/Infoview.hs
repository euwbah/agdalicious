{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

-- | Wire format of the custom @agda/infoview@ request.
--
-- The client sends the document and cursor position; the server answers with
-- whatever the infoview should show there: goals, context, diagnostics,
-- actions, and the result of the last goal command.
module Agdalicious.Infoview
  ( infoviewMethod
  , InfoviewParams (..)
  , InfoviewResult (..)
  , Goal (..)
  , ContextEntry (..)
  , Action (..)
  , ActionResult (..)
  , ActionResultNote (..)
  ) where

import Data.Aeson (FromJSON, ToJSON, Value)
import Data.Text (Text)
import GHC.Generics (Generic)
import Language.LSP.Protocol.Types (Diagnostic, Position, Range, TextDocumentIdentifier)

-- | Name of the custom LSP method. Keep in sync with @vscode/src/infoview.ts@.
infoviewMethod :: Text
infoviewMethod = "agda/infoview"

data InfoviewParams = InfoviewParams
  { textDocument :: TextDocumentIdentifier
  , position :: Position
  }
  deriving (Show, Generic, FromJSON, ToJSON)

-- | One hypothesis in the local context of a goal.
data ContextEntry = ContextEntry
  { reifiedName :: Text
  , binding :: Text
  , originalName :: Maybe Text
  , inScope :: Bool
  }
  deriving (Show, Generic, FromJSON, ToJSON)

-- | A visible goal in the document. Only the goal at the cursor has its
-- context queried and populated; the others carry what @Cmd_load@ already
-- reported.
data Goal = Goal
  { goalId :: Int
  , name :: Text
  -- ^ e.g. @?0@
  , goalType :: Text
  , haveType :: Maybe Text
  -- ^ the type of the expression currently in the hole, when non-empty
  , context :: [Text]
  -- ^ hypotheses, already pretty-printed (@x : N@)
  , contextEntries :: [ContextEntry]
  -- ^ the same hypotheses with their Agda fields, for rich clients
  , range :: Range
  , current :: Bool
  , goalKind :: Maybe Text
  }
  deriving (Show, Generic, FromJSON, ToJSON)

-- | Something the infoview can offer to run: a goal command, a quick fix or
-- another code action. @command@/@arguments@ use @workspace/executeCommand@
-- semantics; @edit@ is a serialized LSP @WorkspaceEdit@.
data Action = Action
  { title :: Text
  , kind :: Text
  -- ^ @edit@, @query@, @quickfix@ or @action@
  , detail :: Maybe Text
  , command :: Maybe Text
  , arguments :: Maybe [Value]
  , edit :: Maybe Value
  , preferred :: Bool
  }
  deriving (Show, Generic, FromJSON, ToJSON)

-- | A note produced by running a goal command, shown in the infoview (and,
-- for commands triggered outside it, as an editor notification).
data ActionResultNote = ActionResultNote
  { level :: Text
  -- ^ @error@, @warning@ or @info@
  , text :: Text
  }
  deriving (Show, Generic, FromJSON, ToJSON)

-- | The result of running a goal command.
data ActionResult = ActionResult
  { changed :: Bool
  -- ^ whether the command edited the document
  , notes :: [ActionResultNote]
  }
  deriving (Show, Generic, FromJSON, ToJSON)

data InfoviewResult = InfoviewResult
  { documentVersion :: Maybe Int
  , goals :: [Goal]
  , diagnostics :: [Diagnostic]
  , actions :: [Action]
  , messages :: [Text]
  -- ^ plain-text fallback (the diagnostics' messages)
  }
  deriving (Show, Generic, FromJSON, ToJSON)
