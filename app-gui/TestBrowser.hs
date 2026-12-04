-- Finds PostScript test files on disk, pairs them with reference images, and runs them.
module TestBrowser
  ( discoverTestCases,
    loadTestExecution,
  )
where

import Control.Exception (SomeException, catch)
import Control.Monad (filterM)
import Data.Char (toLower)
import Data.List (nubBy, sortOn)
import PostScript (executeScript)
import PostScript.Types (PSState)
import System.Directory
  ( doesDirectoryExist,
    doesFileExist,
    listDirectory,
  )
import System.FilePath
  ( dropExtension,
    takeBaseName,
    takeExtension,
    (</>),
  )
import Types (TestCase (..))

-- | Supported image extensions for reference images
imageExtensions :: [String]
imageExtensions = [".jpg", ".png"]

-- | Discover test cases from a specified target or standard fallback directories
discoverTestCases :: Maybe FilePath -> IO [TestCase]
discoverTestCases mTarget = case mTarget of
  Just path -> do
    isFile <- doesFileExist path
    if isFile
      then do
        tc <- makeTestCase path
        pure [tc]
      else do
        isDir <- doesDirectoryExist path
        if isDir
          then scanDirectory path
          else pure []
  Nothing -> do
    let defaultDirs =
          [ "test/working_graphics",
            "test/Examples",
            "Project/postscript-interpreter/test/working_graphics",
            "Project/postscript-interpreter/test/Examples"
          ]
    existingDirs <- filterM doesDirectoryExist defaultDirs
    results <- concat <$> mapM scanDirectoryRecursively existingDirs
    let uniqueCases = nubBy (\a b -> testName a == testName b) results
    pure (sortOn testName uniqueCases)

-- | Check if a file has a .ps or .eps extension.
isPostScriptFile :: FilePath -> Bool
isPostScriptFile f = map toLower (takeExtension f) `elem` [".ps", ".eps"]

-- | Scan a directory (non-recursive) for .ps files
scanDirectory :: FilePath -> IO [TestCase]
scanDirectory dir = do
  entries <- listDirectory dir
  let psFiles = filter isPostScriptFile entries
  cases <- mapM (makeTestCase . (dir </>)) psFiles
  pure (sortOn testName cases)

-- | Scan a directory and subdirectories recursively for .ps files
scanDirectoryRecursively :: FilePath -> IO [TestCase]
scanDirectoryRecursively dir = do
  entries <- listDirectory dir
  let fullPaths = map (dir </>) entries
  files <- filterM doesFileExist fullPaths
  subdirs <- filterM doesDirectoryExist fullPaths
  let psFiles = filter isPostScriptFile files
  directCases <- mapM makeTestCase psFiles
  nestedCases <- concat <$> mapM scanDirectoryRecursively subdirs
  pure (directCases ++ nestedCases)

-- | Form a TestCase given a .ps file path, discovering matching sister image(s) for all pages
makeTestCase :: FilePath -> IO TestCase
makeTestCase psPath = do
  let name = takeBaseName psPath
  images <- findPageImages psPath
  pure
    TestCase
      { testName = name,
        psFilePath = psPath,
        refImagePaths = images
      }

-- | Discovers reference images for all pages of a document
findPageImages :: FilePath -> IO [FilePath]
findPageImages psPath = do
  let baseWithoutExt = dropExtension psPath
  numbered <- findNumberedImages baseWithoutExt 1
  if not (null numbered)
    then pure numbered
    else do
      mSingle <- findFirstExisting [baseWithoutExt ++ ext | ext <- imageExtensions]
      pure (maybe [] (: []) mSingle)

-- | Find sequence of numbered images: base_1, base_2, ... up to 20
findNumberedImages :: FilePath -> Int -> IO [FilePath]
findNumberedImages base pageNum
  | pageNum > 20 = pure []
  | otherwise = do
      let nStr = show pageNum
          candidates = [base ++ "_" ++ nStr ++ ext | ext <- imageExtensions]
      mFound <- findFirstExisting candidates
      case mFound of
        Just path -> do
          rest <- findNumberedImages base (pageNum + 1)
          pure (path : rest)
        Nothing ->
          -- Stop at first missing page if pageNum > 1
          pure []

-- | Return the first file path in the list that exists on disk.
findFirstExisting :: [FilePath] -> IO (Maybe FilePath)
findFirstExisting [] = pure Nothing
findFirstExisting (candidate : rest) = do
  exists <- doesFileExist candidate
  if exists
    then pure (Just candidate)
    else findFirstExisting rest

-- | Executes the .ps file at path and returns the executed state or error string
loadTestExecution :: FilePath -> IO (Either String PSState)
loadTestExecution path = do
  eContent <- (Right <$> readFile path) `catch` (\(ex :: SomeException) -> pure (Left (show ex)))
  case eContent of
    Left err -> pure (Left err)
    Right content -> executeScript content
