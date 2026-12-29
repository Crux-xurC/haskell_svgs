{-# LANGUAGE OverloadedStrings #-}
-- | What every tool of tezcatlipoca's bus is: verbs, each a pure function from its parameters to a value, served as
-- JSON lines. A request is @{"id": 1, "verb": "cell.of", "params": {...}}@ on a line of stdin; the answer is
-- @{"id": 1, "ok": true, "value": ...}@ or @{"id": 1, "ok": false, "error": "..."}@ on a line of stdout.
--
-- The value is evaluated whole before it is written ('force'): inside a verb anything may be lazy, but nothing leaves
-- half done, and a failure in it (an 'error') is an answer, not the end of the tool.
module Tzp.Tool
  ( Verb (..)
  , Params
  , run
  , runWith
  , answer
  , answerWith
  , number
  , numberOr
  , int
  ) where

import Control.DeepSeq (force)
import Control.Exception (SomeException, evaluate, try)
import Data.Aeson
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Char8 qualified as B
import Data.ByteString.Lazy.Char8 qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import GHC.IO.Encoding (setFileSystemEncoding, setLocaleEncoding)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO
import Text.Read (readMaybe)

type Params = Object

data Verb = Verb
  { verbId :: Text
  , verbDoc :: Text
  , verbRun :: Params -> Either String Value
  }

-- | The tool's main: no words, the verbs served (the bus keeps it running); @--once VERB JSON@, one answer and the end;
-- @--verbs@, what it takes.
run :: [Verb] -> IO ()
run = runWith (pure . Right)

-- | 'run', the parameters first made ready by what may read the world (a file a parameter names): the verbs stay pure.
runWith :: (Params -> IO (Either String Params)) -> [Verb] -> IO ()
runWith ready verbs = do
  -- (whatever the locale: a word may be in any language)
  setFileSystemEncoding utf8 >> setLocaleEncoding utf8 >> hSetEncoding stderr utf8
  args <- getArgs
  case args of
    [] -> serve ready verbs
    ["--once", v, params] -> once ready verbs v params
    ["--verbs"] -> BL.putStrLn (encode (object [K.fromText (verbId v) .= verbDoc v | v <- verbs]))
    _ -> hPutStrLn stderr "a tool of tezcatlipoca's bus: (nothing) | --once VERB JSON | --verbs" >> exitFailure

serve :: (Params -> IO (Either String Params)) -> [Verb] -> IO ()
serve ready verbs = do
  hSetBuffering stdout LineBuffering
  hSetBinaryMode stdin True
  let loop = do
        end <- hIsEOF stdin
        if end
          then pure ()
          else do
            line <- B.hGetLine stdin
            out <- reply ready verbs line
            BL.putStrLn out
            hFlush stdout
            loop
  loop

once :: (Params -> IO (Either String Params)) -> [Verb] -> String -> String -> IO ()
once ready verbs v params = case eitherDecodeStrict (encodeUtf8 (T.pack params)) of
  Left e -> hPutStrLn stderr ("not JSON: " <> e) >> exitFailure
  Right p -> do
    got <- answerWith ready verbs (T.pack v) p
    case got of
      Right value -> BL.putStrLn (encode value)
      Left e -> hPutStrLn stderr e >> exitFailure

-- | A line asked -> the line answered.
reply :: (Params -> IO (Either String Params)) -> [Verb] -> B.ByteString -> IO BL.ByteString
reply ready verbs line = case eitherDecodeStrict line of
  Left e -> pure (encode (object ["id" .= Null, "ok" .= False, "error" .= ("not JSON: " <> e)]))
  Right req -> do
    let ident = KM.lookup "id" req
        verb = case KM.lookup "verb" req of Just (String t) -> t; _ -> ""
        params = case KM.lookup "params" req of Just (Object o) -> o; _ -> mempty
    got <- answerWith ready verbs verb params
    pure $ encode $ object $ ("id" .= ident) : case got of
      Right value -> ["ok" .= True, "value" .= value]
      Left e -> ["ok" .= False, "error" .= e]

-- | 'answer', the parameters made ready first (a failure there, too, is said).
answerWith :: (Params -> IO (Either String Params)) -> [Verb] -> Text -> Params -> IO (Either String Value)
answerWith ready verbs verb params = do
  r <- try (ready params)
  case r of
    Left (e :: SomeException) -> pure (Left (takeWhile (/= '\n') (show e)))
    Right (Left e) -> pure (Left e)
    Right (Right p) -> answer verbs verb p

-- | One verb on its parameters, evaluated whole; a failure inside it is said.
answer :: [Verb] -> Text -> Params -> IO (Either String Value)
answer verbs verb params = case [v | v <- verbs, verbId v == verb] of
  [] -> pure (Left ("no verb " <> T.unpack verb <> " (" <> T.unpack (T.intercalate ", " (map verbId verbs)) <> ")"))
  v : _ -> do
    r <- try (evaluate (force (verbRun v params)))
    pure $ case r of
      Left (e :: SomeException) -> Left (takeWhile (/= '\n') (show e))
      Right x -> x

-- | A number given, as JSON or as the text of one (a line typed gives text).
number :: Text -> Params -> Either String Double
number k p = case KM.lookup (K.fromText k) p of
  Just (Number n) -> Right (realToFrac n)
  Just (String s) | Just n <- readMaybe (T.unpack s) -> Right n
  Just _ -> Left (T.unpack k <> ": a number")
  Nothing -> Left (T.unpack k <> " is needed")

numberOr :: Double -> Text -> Params -> Either String Double
numberOr d k p = if KM.member (K.fromText k) p then number k p else Right d

int :: Text -> Params -> Either String Int
int k p = do
  n <- number k p
  if n == fromIntegral (round n :: Int) then Right (round n) else Left (T.unpack k <> ": a whole number")
