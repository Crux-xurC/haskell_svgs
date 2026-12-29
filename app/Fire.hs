{-# LANGUAGE OverloadedStrings #-}
-- | fire --list "PROGRAM VERB" --calc "PROGRAM VERB" --write COLUMN[,COLUMN] TABLE.jsonl
-- Asks the list program which rows are to settle, asks a person about the first, has the calculation judge the answer, writes
-- the columns it gives into that row, and asks for the list again, until it is empty. docs/fire.md.
module Main (main) where

import Control.Exception (IOException, try)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString.Char8 qualified as B
import Data.ByteString.Lazy qualified as L
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Text.IO qualified as TIO
import GHC.IO.Encoding (setFileSystemEncoding, setLocaleEncoding)
import System.Console.Haskeline
import System.Directory
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO
import System.Process (readProcessWithExitCode)
import Tzp.Fire

data Env = Env { lister, calc :: [String], columns :: [Text], table :: FilePath }

-- | A row written: the columns before, and as they were left.
data Written = Written Text [(Text, Value)] [(Text, Value)]

main :: IO ()
main = do
  mapM_ ($ utf8) [setLocaleEncoding, setFileSystemEncoding]
  mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr]
  args <- getArgs
  code <- case options args (Env [] [] [] "") of
    Left e -> 2 <$ TIO.hPutStrLn stderr (e <> "\nusage: fire --list \"PROGRAM VERB\" --calc \"PROGRAM VERB\" --write COLUMN[,COLUMN] TABLE.jsonl")
    Right env -> do
      there <- doesFileExist (table env)
      if not there then 1 <$ hPutStrLn stderr (table env <> ": no such table") else do
        path <- canonicalizePath (table env)
        putStrLn (path <> "  writes: " <> T.unpack (T.intercalate ", " (columns env)) <> "  (:? help)")
        runInputT defaultSettings (next env { table = path } [] [] Nothing)
  exitWith (if code == 0 then ExitSuccess else ExitFailure code)

options :: [String] -> Env -> Either Text Env
options as env = case as of
  "--list" : p : r | length (words p) >= 2 -> options r env { lister = words p }
  "--calc" : p : r | length (words p) >= 2 -> options r env { calc = words p }
  "--write" : c : r | cs <- T.splitOn "," (T.pack c), all (not . T.null) cs -> if "id" `elem` cs then Left "--write: not id" else options r env { columns = cs }
  [t] | take 1 t /= "-" ->
    if null (lister env) || null (calc env) || null (columns env) then Left "--list, --calc and --write are needed" else Right env { table = t }
  a : _ -> Left ("not understood: " <> T.pack a)
  [] -> Left "no table"

-- | later: put off for this run only. from: the row to ask first, if it is in the list.
next :: Env -> [Text] -> [Written] -> Maybe Text -> InputT IO Int
next env later past from = liftIO (asked (lister env) (object ["table" .= table env]) items) >>= \got -> case got of
  Left e -> 1 <$ say ["the list: " <> e]
  Right is -> do
    let (off, on) = (filter ((`elem` later) . itemId) is, filter ((`notElem` later) . itemId) is)
        left = T.pack (show (length on)) <> " left" <> (if null off then "" else ", put off: " <> T.intercalate " " (map itemId off))
    case maybe on (\f -> filter ((== f) . itemId) on <> filter ((/= f) . itemId) on) from of
      [] -> 0 <$ say [left]
      i : _ -> say (["", "[" <> left <> "] " <> itemId i] <> ["  " <> why i | not (T.null (why i))]) >> question i
  where
    say = liftIO . mapM_ TIO.putStrLn
    again i t = say ["  " <> t] >> question i
    question i = getInputLine (T.unpack ("  " <> (if T.null (ask i) then "?" else ask i) <> " > ")) >>= \line -> case T.strip . T.pack <$> line of
      Nothing -> 0 <$ say [""]
      Just ":q" -> pure 0
      Just ":s" -> next env (itemId i : later) past Nothing
      Just ":b" -> back i
      Just a | T.isPrefixOf ":" a -> again i "an answer; or :s later (this run), :b take back the last one written, :q leave"
             | otherwise -> answered i a
    answered i a = liftIO (asked (calc env) (object ["table" .= table env, "id" .= itemId i, "answer" .= a]) verdict) >>= \got -> case got of
      Left e -> again i ("the calculation: " <> e)
      Right (Verdict Nothing t) -> again i ("not taken: " <> t)
      Right (Verdict (Just new) t) -> liftIO (put env (itemId i) new) >>= \done -> case done of
        Left e -> again i ("not written: " <> e)
        Right was -> do
          say ["  " <> (if T.null t then "" else t <> "  ") <> "-> " <> itemId i <> ": " <> T.intercalate ", " [k <> " = " <> decodeUtf8Lenient (L.toStrict (encode v)) | (k, v) <- new]]
          next env later (Written (itemId i) was new : past) Nothing
    back i = case past of
      [] -> again i "nothing written yet"
      Written w was new : older -> liftIO (try (B.readFile (table env))) >>= \got -> case either (Left . shown) (columnsOf w (map fst new)) got of
        Right now | same now new -> liftIO (put env w was) >>= either (again i) (const (say ["  " <> w <> ": as it was"] >> next env (filter (/= w) later) older (Just w)))
                  | otherwise -> again i (w <> " was changed since: not taken back")
        Left e -> again i e
    same a b = all (\(k, v) -> fmap snd (find ((== k) . fst) a) == Just v) b

shown :: IOException -> Text
shown = T.pack . show

-- | The table read again and written at once, beside and then in its place. What the columns were, back.
put :: Env -> Text -> [(Text, Value)] -> IO (Either Text [(Text, Value)])
put env i new = either (Left . shown) id <$> try (do
  text <- B.readFile (table env)
  case (,) <$> columnsOf i (map fst new) text <*> writeRow (columns env) i new text of
    Left e -> pure (Left e)
    Right (was, text') -> do
      let beside = table env <> ".fire"
      B.writeFile beside text'
      copyPermissions (table env) beside
      renameFile beside (table env)
      pure (Right was))

-- | PROGRAM ... --once VERB PARAMS, as the bus runs a oneshot tool.
asked :: [String] -> Value -> (B.ByteString -> Either Text a) -> IO (Either Text a)
asked words' params f = do
  let run = readProcessWithExitCode (head' words') (drop 1 (init words') <> ["--once", last words', T.unpack (decodeUtf8Lenient (L.toStrict (encode params)))]) ""
  got <- try run
  pure (case got of
    Left e -> Left (shown e)
    Right (ExitSuccess, out, _) -> f (encodeUtf8 (T.pack out))
    Right (ExitFailure n, _, err) -> Left (if null (words err) then T.pack (head' words') <> ": exit " <> T.pack (show n) else T.strip (T.pack err)))
  where head' = concat . take 1
