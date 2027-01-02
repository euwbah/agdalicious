-- | Hover texts, as markdown, in five parts (each left out if empty):
--
-- 1. what it is: its type, as Agda code
-- 2. a short explanation
-- 3. an example, or its definition if that is short
-- 4. links to its documentation
-- 5. a long explanation, under a rule
module Agdalicious.Hover (Info (..), render) where

import Data.Text (Text)
import Data.Text qualified as T

data Info = Info
  { signature :: [Text]
  , summary :: [Text]
  , code :: [Text]
  , links :: [(Text, Text)]
  -- ^ (label, url)
  , details :: [Text]
  }

instance Semigroup Info where
  Info a b c d e <> Info a' b' c' d' e' = Info (a <> a') (b <> b') (c <> c') (d <> d') (e <> e')

instance Monoid Info where
  mempty = Info [] [] [] [] []

render :: Info -> Text
render Info {signature, summary, code, links, details} =
  T.intercalate "\n\n" . filter (not . T.null) $
    [ agda signature
    , lf (T.intercalate "\n\n" summary)
    , agda code
    , lf (T.intercalate " · " ["[" <> l <> "](" <> u <> ")" | (l, u) <- links])
    , if null details then "" else "---\n\n" <> lf (T.intercalate "\n\n" details)
    ]
  where
    lf = T.replace "\r" "\n" . T.replace "\r\n" "\n"
    -- A fence must be longer than any backtick run in the code, so that a
    -- line such as a literate Agda fence inside a declaration cannot close
    -- the block early and turn the rest of the hover into raw code.
    agda [] = ""
    agda ls =
      let body = T.intercalate "\n" (map lf ls)
          fence = T.replicate (max 3 (1 + maximum (0 : map (longestRun . T.unpack . lf) ls))) "`"
      in fence <> "agda\n" <> body <> "\n" <> fence
    longestRun = go 0 0
      where
        go best run [] = max best run
        go best run (c : cs)
          | c == '`' = go best (run + 1) cs
          | otherwise = go (max best run) 0 cs
