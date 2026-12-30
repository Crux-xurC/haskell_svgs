-- | The object list: what a diagram file holds, one arrow a line; a point is the
-- arrow from itself to itself. Every source format is brought to this.
module Nonsense.List
  ( Pos
  , Problem (..)
  , Object (..)
  , Kind (..)
  , Arrow (..)
  , Meaning (..)
  , Diagram (..)
  , sorted
  , encodeList
  ) where

import           Data.Aeson           (Encoding, Series, pairs, (.=))
import           Data.Aeson.Encoding  (encodingToLazyByteString)
import qualified Data.ByteString.Lazy as BL
import           Data.List            (sortOn)
import qualified Data.Set             as S
import           Data.Text            (Text)
import qualified Data.Text            as T

-- | Line and column in the source, from 1.
type Pos = (Int, Int)

data Problem = Problem { problemLine :: Int, problemText :: Text }
  deriving (Eq, Ord, Show)

data Kind = Point | Box
  deriving (Eq, Show)

-- | A node, or a box that holds others.
data Object = Object
  { objId    :: Text
  , objKind  :: Kind
  , objLabel :: Maybe Text
  , objNote  :: Maybe Text  -- ^ the small print under a label
  , objShape :: Maybe Text
  , objPos   :: Pos         -- ^ where it is first named
  }
  deriving (Eq, Show)

-- | What an arrow says: its two ends are related, or the first contains the
-- second.
data Meaning = Relates | Contains
  deriving (Eq, Show)

data Arrow = Arrow
  { arrFrom    :: Text
  , arrTo      :: Text
  , arrMeaning :: Meaning
  , arrLabel   :: Maybe Text
  , arrDash    :: Bool
  , arrThick   :: Bool
  , arrHead    :: Bool
  , arrBoth    :: Bool      -- ^ a head at the start too
  , arrPos     :: Pos
  }
  deriving (Eq, Show)

data Diagram = Diagram
  { diaName    :: Text
  , diaObjects :: [Object]
  , diaArrows  :: [Arrow]
  }
  deriving (Eq, Show)

-- | In the order of the source, so that the list can be read beside it.
sorted :: Diagram -> Diagram
sorted d = d
  { diaObjects = sortOn objPos (diaObjects d)
  , diaArrows  = sortOn arrPos (diaArrows d)
  }

-- | The arrows with the ids they get: @f1@, @f2@ … in the source's order, past any
-- that an object has; the relations first, then what contains what.
numbered :: Diagram -> [(Text, Arrow)]
numbered d = zip free (said Relates ++ said Contains)
  where
    said m = [a | a <- diaArrows d, arrMeaning a == m]
    taken = S.fromList (map objId (diaObjects d))
    free  = filter (`S.notMember` taken) ["f" <> T.pack (show n) | n <- [1 :: Int ..]]

-- | JSON lines: the map's name, the file it is from and that one's format, the objects, the arrows. Each but the first has
-- @id@, @from@ and @to@, all three the same for an object. A containment arrow
-- has the @kind@ @contain@, and comes after the others.
encodeList :: Text -> Text -> Diagram -> BL.ByteString
encodeList format source d = BL.concat (map line (header : map object (diaObjects d) ++ map arrow (numbered d)))
  where
    line e    = encodingToLazyByteString e <> "\n"
    header    = pairs ("map" .= diaName d <> "source" .= source <> "format" .= format)

    object :: Object -> Encoding
    object o = pairs $
      ends (objId o) (objId o) (objId o)
        <> may "label" (objLabel o)
        <> may "note" (objNote o)
        <> may "shape" (objShape o)
        <> flag "box" (objKind o == Box)
        <> "line" .= fst (objPos o)

    arrow :: (Text, Arrow) -> Encoding
    arrow (i, a) = pairs $
      ends i (arrFrom a) (arrTo a)
        <> (if arrMeaning a == Contains then "kind" .= ("contain" :: Text) else mempty)
        <> may "label" (arrLabel a)
        <> flag "dash" (arrDash a)
        <> flag "thick" (arrThick a)
        <> (if arrHead a || arrMeaning a == Contains then mempty else "head" .= False)
        <> flag "both" (arrBoth a)
        <> "line" .= fst (arrPos a)

    ends i a b = "id" .= i <> "from" .= a <> "to" .= b
    may k     = maybe mempty (k .=)
    flag k on = if on then k .= True else mempty :: Series
