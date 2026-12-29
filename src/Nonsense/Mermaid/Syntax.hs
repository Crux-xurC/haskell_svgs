-- | The small pieces of mermaid's flowchart syntax: ids, labels in their
-- brackets, links. Each reader takes the text at a point and gives what it read
-- and what is left, or 'Nothing' if it is not that.
module Nonsense.Mermaid.Syntax
  ( takeId
  , takeLabel
  , takeLink
  , Link (..)
  , plain
  , split
  ) where

import           Data.Char  (chr, isAlphaNum, isDigit, isSpace)
import           Data.List  (maximumBy, nub)
import           Data.Maybe (listToMaybe, mapMaybe)
import           Data.Ord   (comparing)
import           Data.Text  (Text)
import qualified Data.Text  as T
import           Text.Read  (readMaybe)

-- | Letters of any script, digits and @_@; a @-@ or @.@ only between them, as
-- elsewhere it begins a link.
takeId :: Text -> Maybe (Text, Text)
takeId t = case T.span word t of
  ("", _)      -> Nothing
  (a, rest)    -> case T.uncons rest of
    Just (c, more) | c `elem` ("-." :: String), Just (b, end) <- takeId more
                   -> Just (a <> T.cons c b, end)
    _              -> Just (a, rest)
  where
    word c = isAlphaNum c || c == '_'

-- | A label in one of the node brackets: its shape (mermaid's name), its text.
takeLabel :: Text -> Maybe ((Text, Text), Text)
takeLabel t = listToMaybe (mapMaybe group openings)
  where
    openings = nub [open | (open, _, _) <- shapes]
    -- "[/" closes in two ways: the one that comes first
    group open = case mapMaybe try [s | s@(o, _, _) <- shapes, o == open] of
      []    -> Nothing
      found -> Just (maximumBy (comparing (T.length . snd)) found)
    try (open, close, shape) = do
      inside <- T.stripPrefix open t
      (text, rest) <- case T.stripPrefix "\"" (T.stripStart inside) of
        Just quoted -> do
          (a, b) <- upTo "\"" quoted
          (,) a <$> T.stripPrefix close (T.stripStart b)
        Nothing     -> upTo close inside
      Just ((shape, text), rest)

upTo :: Text -> Text -> Maybe (Text, Text)
upTo end t = case T.breakOn end t of
  (_, "")   -> Nothing
  (a, rest) -> Just (a, T.drop (T.length end) rest)

-- | Longer openings first: @[(@ is not a @[@.
shapes :: [(Text, Text, Text)]
shapes =
  [ ("(((", ")))", "doublecircle"), ("((", "))", "circle"), ("([", "])", "stadium")
  , ("[[", "]]", "subroutine"), ("[(", ")]", "cylinder"), ("{{", "}}", "hexagon")
  , ("[/", "/]", "lean_right"), ("[/", "\\]", "trapezoid")
  , ("[\\", "\\]", "lean_left"), ("[\\", "/]", "inv_trapezoid")
  , ("[", "]", "square"), ("(", ")", "round"), ("{", "}", "diamond"), (">", "]", "odd")
  ]

data Link = Link
  { linkText  :: Text
  , linkDash  :: Bool
  , linkThick :: Bool
  , linkHead  :: Bool
  , linkBoth  :: Bool
  }
  deriving (Eq, Show)

-- | A link with its text, written either way: @-->|text|@ or @-- text -->@.
takeLink :: Text -> Maybe (Link, Text)
takeLink t0 = listToMaybe (mapMaybe stroke [('-', False, False), ('=', False, True), ('.', True, False)])
  where
    (both, t) = maybe (False, t0) ((,) True) (T.stripPrefix "<" t0)

    stroke (c, dash, thick) = do
      (inner, headed, rest) <- if dash then dotted t else solid c t
      -- "<" needs a head at the other end too
      if both && not headed then Nothing else Just ()
      (text, end) <- case (inner, T.stripPrefix "|" (T.stripStart rest)) of
        ("", Just more) -> upTo "|" more
        _               -> Just (inner, rest)
      Just (Link (unquote text) dash thick headed both, end)

    -- "--" and a head, or three and more; "--" alone opens a text
    solid c s =
      let (run, rest) = T.span (== c) s
          n = T.length run
      in if n < 2 then Nothing else case ending rest of
           Just r         -> Just ("", True, r)
           _ | n >= 3     -> Just ("", False, rest)
             | otherwise  -> closing (T.replicate 2 (T.singleton c)) rest $ \r ->
                 case solid c r of
                   Just ("", h, end) -> Just (h, end)
                   _                 -> Nothing

    dotted s = do
      rest <- T.stripPrefix "-." s
      let more = T.dropWhile (== '.') rest
      case T.stripPrefix "-" more of
        Just r  -> let (h, end) = arrowhead r in Just ("", h, end)
        Nothing -> closing "." rest $ \r -> do
          r' <- T.stripPrefix "-" (T.dropWhile (== '.') r)
          Just (arrowhead r')
    arrowhead r = maybe (False, r) ((,) True) (ending r)

    -- the text goes to the first place where a link of this kind ends
    closing :: Text -> Text -> (Text -> Maybe (Bool, Text)) -> Maybe (Text, Bool, Text)
    closing mark s end = go 0
      where
        go from = case T.breakOn mark (T.drop from s) of
          (_, "") -> Nothing
          (a, r)  -> case end r of
            Just (h, rest) | text <- T.strip (T.take (from + T.length a) s), not (T.null text)
              -> Just (text, h, rest)
            _ -> go (from + T.length a + 1)

    -- a head; the letters are heads only where no id could go on from them
    ending r = case T.uncons r of
      Just ('>', rest) -> Just rest
      Just (c, rest) | c `elem` ("ox" :: String), maybe True (isSpace . fst) (T.uncons rest) -> Just rest
      _ -> Nothing

unquote :: Text -> Text
unquote s = maybe s id (T.stripPrefix "\"" (T.strip s) >>= T.stripSuffix "\"")

-- | A label and its small print: @name\<br\>\<small\>what it is\</small\>@.
split :: Text -> (Maybe Text, Maybe Text)
split t = case T.breakOn "<small>" t of
  (name, note) | not (T.null (plain name)) -> (some (plain name), some (plain note))
  _                                        -> (some (plain t), Nothing)
  where
    some s = if T.null s then Nothing else Just s

-- | One line of text: no tags of mermaid's, its entities (@#quot;@) read, and a line
-- break, written @\<br\>@ or @\\n@, a space.
plain :: Text -> Text
plain = T.unwords . T.words . entities . T.replace "\\n" " " . tags
  where
    tags s = case T.breakOn "<" s of
      (a, "") -> a
      (a, r)
        | Just (tag, rest) <- upTo ">" (T.drop 1 r), name tag `elem` known
            -> a <> (if name tag == "br" then " " else "") <> tags rest
        | otherwise -> a <> "<" <> tags (T.drop 1 r)
    name  = T.toLower . T.takeWhile isAlphaNum . T.dropWhile (`elem` ("/ " :: String))
    known = ["br", "small", "b", "i", "u", "em", "strong", "sub", "sup", "span", "code", "p", "div"]

    entities s = case T.findIndex (`elem` ("#&" :: String)) s of
      Nothing -> s
      Just i  ->
        let (a, r) = T.splitAt i s
            (word, end) = T.span (\c -> isAlphaNum c || c == '#') (T.drop 1 r)
        in case (T.uncons end, entity (T.dropWhile (== '#') word)) of
             (Just (';', rest), Just c) -> a <> T.singleton c <> entities rest
             _                          -> a <> T.take 1 r <> entities (T.drop 1 r)
    entity w
      | not (T.null w), T.all isDigit w = readMaybe (T.unpack w) >>= \n -> if n < 0x110000 then Just (chr n) else Nothing
      | otherwise = lookup w [("quot", '"'), ("lt", '<'), ("gt", '>'), ("amp", '&'), ("apos", '\''), ("nbsp", ' '), ("hash", '#')]
