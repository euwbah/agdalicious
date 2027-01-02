-- | Agda document model: tokens and `{!!}` holes/goals from Agda's `Cmd_load` JSON response.
--
-- Agda locates tokens in `[from, to)` ranges by counting characters where 1 = first character.
--
-- LSP locates text by lines and columns by UTF-16 code units from 0 ('Position'), which is read
-- from 'Rope's of the virtual filesystem of the LSP.
--
-- Important: Agda counts line endings as one character (LF), whereas the LSP's VFS on windows
-- stores CRLF text. Token positions must be converted correctly.
module Agdalicious.Document
  ( Document (..),
    Token (..),
    Goal (..),
    fromResponses,
    tokenAt,
    goalAt,
    offsetOf,
    positionOf,
    rangeOf,
    slice,
  )
where

import Control.Lens ((^..), (^?))
import Data.Aeson qualified as Aeson
import Data.Aeson.Lens (key, values, _Integral, _String)
import Data.List (find, minimumBy, nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Ord (comparing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Mixed.Rope (Rope)
import Data.Text.Mixed.Rope qualified as Rope
import Data.Text.Utf16.Lines qualified as Lines
import Language.LSP.Protocol.Types (Position (..), Range (..))

data Document = Document
  { tokens :: [Token],
    goals :: [Goal]
  }

-- | A highlighted piece of a document.
data Token = Token
  { -- | `[from, to)` range in characters according to Agda. 1 = first character,
    -- new lines count as one character whether CRLF or LF.
    from, to :: Int,
    -- | what it is: @keyword@, @function@, @bound@, @module@, ...
    atoms :: [Text],
    -- | where it is defined, if it is a name
    site :: Maybe (FilePath, Int)
  }

-- | A hole, by its interaction point number, with the type and kind Agda
-- reported for it in @AllGoalsWarnings@ when available.
data Goal = Goal
  { goal :: Int,
    goalFrom,
    goalTo :: Int,
    goalType :: Maybe Text,
    goalKind :: Maybe Text
  }
  deriving (Eq, Show)

fromResponses :: [Aeson.Value] -> Document
fromResponses responses =
  Document
    { tokens =
        [ Token f t (n ^.. key "atoms" . values . _String) site
        | r <- responses,
          r ^? key "kind" . _String == Just "HighlightingInfo",
          n <- r ^.. key "info" . key "payload" . values,
          let site =
                (,) . T.unpack
                  <$> n ^? key "definitionSite" . key "filepath" . _String
                  <*> n ^? key "definitionSite" . key "position" . _Integral,
          [f, t] <- [n ^.. key "range" . values . _Integral]
        ],
      goals = nub goals'
    }
  where
    visible =
      Map.fromList
        [ (i, (g ^? key "kind" . _String, g ^? key "type" . _String))
        | r <- responses,
          r ^? key "info" . key "kind" . _String == Just "AllGoalsWarnings",
          g <- r ^.. key "info" . key "visibleGoals" . values,
          Just i <- [g ^? key "constraintObj" . key "id" . _Integral]
        ]
    goals' =
      [ Goal i f t ty k
      | r <- responses,
        r ^? key "kind" . _String == Just "InteractionPoints",
        p <- r ^.. key "interactionPoints" . values,
        Just i <- [p ^? key "id" . _Integral],
        Just f <- [p ^? key "range" . values . key "start" . key "pos" . _Integral],
        Just t <- [p ^? key "range" . values . key "end" . key "pos" . _Integral],
        let (k, ty) = Map.findWithDefault (Nothing, Nothing) i visible
      ]

-- | The innermost token at an offset (a name, if there are several).
tokenAt :: Int -> [Token] -> Maybe Token
tokenAt off ts = case [t | t <- ts, from t <= off, off < to t] of
  [] -> Nothing
  hits -> Just (minimumBy (comparing (\t -> (to t - from t, isNothing (site t)))) hits)

goalAt :: Int -> [Goal] -> Maybe Goal
goalAt off = find (\g -> goalFrom g <= off && off < goalTo g)

-- | The text with line endings normalized to LF so VFS positions match Agda's character offsets.
normalizeToLF :: Rope -> Rope
normalizeToLF = Rope.fromText . T.replace "\r\n" "\n" . Rope.toText

-- | Converts from 0-based UTF-16 code unit offsets from LSP to 1-based char offsets used by Agda.
offsetOf :: Position -> Rope -> Maybe Int
offsetOf (Position l c) t =
  (+ 1) . fromIntegral . Rope.charLength . fst
  <$> Rope.utf16SplitAtPosition (Lines.Position (fromIntegral l) (fromIntegral c)) (normalizeToLF t)

-- | Converts from 1-based char offsets used by Agda to 0-based line & column UTF-16 code unit
-- offsets in LSP.
positionOf :: Int -> Rope -> Position
positionOf off t = Position (fromIntegral l) (fromIntegral c)
  where
    Lines.Position l c = Rope.utf16LengthAsPosition (fst (Rope.charSplitAt (fromIntegral (off - 1)) (normalizeToLF t)))

rangeOf :: Int -> Int -> Rope -> Range
rangeOf f t r = Range (positionOf f r) (positionOf t r)

-- | The text between two offsets.
slice :: Int -> Int -> Rope -> Text
slice f t =
  Rope.toText
    . fst
    . Rope.charSplitAt (fromIntegral (t - f))
    . snd
    . Rope.charSplitAt (fromIntegral (f - 1))
    . normalizeToLF
