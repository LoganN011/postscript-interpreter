-- Shared data types for the side-by-side PostScript GUI viewer.
module Types where

import Control.Concurrent (ThreadId)
import Control.Concurrent.MVar (MVar)
import Graphics.Gloss.Data.Picture (Picture)

-- | A single test file entry
data TestCase = TestCase
  { testName :: String,
    psFilePath :: FilePath,
    -- | Discovered reference images per page
    refImagePaths :: [FilePath]
  }
  deriving (Show, Eq)

-- | Interactive GUI viewer state
data ViewerState = ViewerState
  { testCases :: [TestCase],
    activeIndex :: Int,
    currentTestPages :: [Picture],
    pageIndex :: Int,
    -- | Pre-loaded reference pictures for each page
    referencePages :: [Picture],
    panOffset :: (Float, Float),
    zoomScale :: Float,
    isDragging :: Bool,
    dragAnchor :: (Float, Float),
    statusMessage :: String,
    currentJobId :: Int,
    activeWorkerTid :: Maybe ThreadId,
    asyncMVar :: MVar (Int, Either String [Picture], String)
  }
