{-# LANGUAGE OverloadedStrings #-}
-- | Cells of a grid of w × h (a letter's cell of a terminal, the grid's image made at that size), from an origin: the
-- first cell is column 1, row 1, as in an editor. Everything else that places or routes works on these two numbers.
module Tzp.Cell (verbs, ready, gridSize, cellOf, cellAt) where

import Data.Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Char8 qualified as B
import Data.Text qualified as T
import Text.Read (readMaybe)
import Tzp.Tool

-- | A grid's two numbers, from its file (tzp grid make writes them in it: data-tzp-grid="W H").
gridSize :: B.ByteString -> Maybe (Double, Double)
gridSize svg = case B.breakSubstring "data-tzp-grid=\"" svg of
  (_, rest) | not (B.null rest) -> case words (B.unpack (B.takeWhile (/= '"') (B.drop 15 rest))) of
    [w, h] -> (,) <$> readMaybe' w <*> readMaybe' h
    _ -> Nothing
  _ -> Nothing
  where
    readMaybe' x = readMaybe x <|> (fromInteger <$> readMaybe x)
    a <|> b = maybe b Just a

-- | grid=PATH given: its w and h, unless they are given too.
ready :: Params -> IO (Either String Params)
ready p = case KM.lookup "grid" p of
  Just (String path) -> do
    svg <- B.readFile (T.unpack path)
    pure $ case gridSize svg of
      Nothing -> Left (T.unpack path <> " is not a grid (tzp grid make makes one)")
      Just (w, h) -> Right (KM.union p (KM.fromList [("w", toJSON w), ("h", toJSON h)]))
  Just _ -> pure (Left "grid: a path")
  Nothing -> pure (Right p)

-- | A point -> the cell it is in.
cellOf :: (Double, Double) -> (Double, Double) -> (Double, Double) -> (Int, Int)
cellOf (w, h) (ox, oy) (x, y) = (floor ((x - ox) / w) + 1, floor ((y - oy) / h) + 1)

-- | A cell -> its top left corner and its middle.
cellAt :: (Double, Double) -> (Double, Double) -> (Int, Int) -> ((Double, Double), (Double, Double))
cellAt (w, h) (ox, oy) (c, r) = ((x, y), (x + w / 2, y + h / 2))
  where
    x = ox + fromIntegral (c - 1) * w
    y = oy + fromIntegral (r - 1) * h

size :: Params -> Either String (Double, Double)
size p = do
  w <- number "w" p
  h <- number "h" p
  if w > 0 && h > 0 then Right (w, h) else Left "w and h: more than 0"

origin :: Params -> Either String (Double, Double)
origin p = (,) <$> numberOr 0 "ox" p <*> numberOr 0 "oy" p

verbs :: [Verb]
verbs =
  [ Verb "cell.of" "x, y, w, h (or grid, a grid's file) [, ox, oy]: the cell (col, row, from 1) the point is in, cells w × h from the origin" $ \p -> do
      (c, r) <- cellOf <$> size p <*> origin p <*> ((,) <$> number "x" p <*> number "y" p)
      Right (object ["col" .= c, "row" .= r])
  , Verb "cell.at" "col, row, w, h (or grid) [, ox, oy]: where the cell is: its top left (x, y) and its middle (cx, cy)" $ \p -> do
      ((x, y), (cx, cy)) <- cellAt <$> size p <*> origin p <*> ((,) <$> int "col" p <*> int "row" p)
      Right (object ["x" .= x, "y" .= y, "cx" .= cx, "cy" .= cy])
  ]
