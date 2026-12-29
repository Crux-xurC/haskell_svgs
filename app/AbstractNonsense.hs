-- | abstract-nonsense: mermaid flowcharts and SVG icons to JSON lines. The paths of
-- the files made go to stdout, one a line; everything else is said on stderr.
module Main (main) where

import           Control.Exception    (IOException, try)
import           Control.Monad        (forM, unless)
import           Data.Aeson           (Value (..), decodeStrict)
import qualified Data.Aeson.KeyMap    as K
import qualified Data.ByteString      as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import           Data.Char            (toLower)
import           Data.List            (partition, sort)
import           Data.Text            (Text)
import qualified Data.Text            as T
import qualified Data.Text.Encoding   as T
import           GHC.IO.Encoding      (setFileSystemEncoding, setLocaleEncoding, utf8)
import           Nonsense.List        (Problem (..))
import           Nonsense.Source
import           System.Directory
import           System.Environment   (getArgs)
import           System.Exit          (exitFailure)
import           System.FilePath
import           System.IO            (hPutStrLn, stderr)

main :: IO ()
main = do
  -- started from a menu, the locale may be plain ASCII; names are not
  setLocaleEncoding utf8
  setFileSystemEncoding utf8
  args <- getArgs
  case args of
    "--out" : dir : files | ok files -> run dir files
    files | ok files -> getXdgDirectory XdgData "abstract_nonsense" >>= (`run` files)
    _ -> do
      mapM_ (hPutStrLn stderr)
        [ "usage: abstract-nonsense [--out DIR] SOURCE..."
        , "  a mermaid flowchart, or a Markdown file with ```mermaid blocks  -> its objects and arrows"
        , "  an .svg, or a folder of them                                    -> the icons, by name"
        , "Each becomes a file of JSON lines in DIR (else ~/.local/share/abstract_nonsense);"
        , "its path is printed." ]
      exitFailure
  where ok files = not (null files) && not (any ((== "-") . take 1) files)

run :: FilePath -> [FilePath] -> IO ()
run out files = do
  createDirectoryIfMissing True out
  dir <- canonicalizePath out
  done <- forM files $ \f -> do
    r <- try (convert dir f)
    case r of
      Right fine -> pure fine
      Left e     -> False <$ say f (show (e :: IOException))
  unless (and done) exitFailure

say :: FilePath -> String -> IO ()
say f t = hPutStrLn stderr ("abstract-nonsense: " <> f <> ": " <> t)

convert :: FilePath -> FilePath -> IO Bool
convert out file = do
  path <- canonicalizePath file
  folder <- doesDirectoryExist path
  if folder then listDirectory path >>= pictures path . sort . filter svg
  else if svg path then pictures path [path]
  else do
    bytes <- BS.readFile path
    case T.decodeUtf8' bytes of
      Left _    -> False <$ say file "not UTF-8 text"
      Right src -> case fromText (ending path `elem` [".md", ".markdown", ".mkd"]) (T.pack path) (name path) (T.dropWhile (== '\xfeff') src) of
        Left bad   -> False <$ mapM_ (problem "") bad
        Right made -> True <$ mapM_ (\m -> mapM_ (problem "note: ") (madeNotes m) >> write out path (madeName m) (madeJson m)) made
  where
    problem kind (Problem n t) = say file ("line " <> show n <> ": " <> kind <> T.unpack t)
    pictures path [] = False <$ say path "there is no .svg in this folder"
    pictures path fs = do
      found <- forM fs $ \f -> do
        let p = path </> f -- (an absolute f is itself)
        r <- try (BS.readFile p)
        case r of
          Left e -> pure (Left (p, show (e :: IOException)))
          Right b -> pure $ case T.decodeUtf8' b of
            Right s | "<svg" `T.isInfixOf` s -> Right (name p, T.pack p, s)
            _ -> Left (p, "it is not an SVG")
      let (bad, good) = partition (either (const True) (const False)) found
      mapM_ (either (uncurry say) (const (pure ()))) bad
      if null good then pure False
      else null bad <$ write out path (name path <> ".icons") (icons (T.pack path) (name path) [g | Right g <- good])

svg :: FilePath -> Bool
svg = (== ".svg") . ending

ending :: FilePath -> String
ending = map toLower . takeExtension

-- | A file's name without its ending (a folder's whole name).
name :: FilePath -> Text
name p = T.pack (if ending p `elem` [".svg", ".mmd", ".mermaid", ".md", ".markdown", ".mkd", ".txt"] then takeBaseName p else takeFileName p)

-- | Put it whole in its place and say where. The same source goes to the same file
-- again; another of its name gets a number.
write :: FilePath -> FilePath -> Text -> BL.ByteString -> IO ()
write out source base json = do
  to <- free [out </> T.unpack base <> n <> ".jsonl" | n <- "" : ["-" <> show k | k <- [2 :: Int ..]]]
  BL.writeFile (to <> ".new") json
  renameFile (to <> ".new") to
  putStrLn to
  where
    free (f : fs) = do
      there <- doesFileExist f
      ours <- if there then (== Just source) . from . BC.takeWhile (/= '\n') <$> BS.readFile f else pure True
      if ours then pure f else free fs
    free [] = error "the numbers do not end"
    from l = case decodeStrict l of
      Just (Object o) | Just (String s) <- K.lookup "source" o -> Just (T.unpack s)
      _ -> Nothing
