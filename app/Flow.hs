{-# LANGUAGE OverloadedStrings #-}
-- | flow: a map's points along its arrows, and the way back to the map (Use.Verbs). A tool of the bus; or, for a terminal,
-- the table written whole to stdout. It writes to no file.
module Main (main) where

import Data.Aeson (Value (String))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Char8 qualified as B
import Data.Text qualified as T
import GHC.IO.Encoding (setFileSystemEncoding, setLocaleEncoding)
import System.Environment (getArgs, withArgs)
import System.Exit (exitWith, ExitCode (..))
import System.IO
import Tzp.Tool (Params, runWith)
import Use.Verbs

main :: IO ()
main = do
  mapM_ ($ utf8) [setLocaleEncoding, setFileSystemEncoding]
  mapM_ (`hSetEncoding` utf8) [stdout, stderr]
  (way, rest) <- options mempty <$> getArgs
  case rest of
    ["show", path] -> whole path showTable way
    ["back", k, path] -> whole path (backTable (T.pack k)) way
    _ | take 1 rest `elem` [[], ["--once"], ["--verbs"]] -> withArgs rest (runWith (ready . (`KM.union` way)) verbs)
    _ -> stop 2 "usage: flow [--towards down|right] [--step N] [--choices FILE] (show TABLE | back 0..9|answers TABLE | --once VERB PARAMS | --verbs)"

options :: Params -> [String] -> (Params, [String])
options p as = case as of
  "--towards" : v : r -> options (KM.insert "towards" (String (T.pack v)) p) r
  "--step" : v : r -> options (KM.insert "step" (String (T.pack v)) p) r
  "--choices" : v : r -> options (KM.insert "choices" (String (T.pack v)) p) r
  _ -> (p, as)

whole :: FilePath -> (Params -> B.ByteString -> Either String B.ByteString) -> Params -> IO ()
whole path f way = do
  p <- withChoices way
  t <- B.readFile path
  either (stop 1) B.putStr (p >>= \p' -> f p' t)

stop :: Int -> String -> IO ()
stop n e = hPutStrLn stderr ("flow: " <> e) >> exitWith (ExitFailure n)
