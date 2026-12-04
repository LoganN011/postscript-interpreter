-- Interactive Gloss GUI for comparing reference images side-by-side with interpreted PostScript.
module Main (main) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, tryTakeMVar)
import Control.Exception (evaluate)
import Data.Maybe (fromMaybe, listToMaybe)
import GlossRender
  ( compilePages,
    pageDimensions,
    paperCanvas,
  )
import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Game
import ImageLoader
  ( loadReferencePicture,
    missingImagePlaceholder,
  )
import PostScript (graphicCommands)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath (takeFileName)
import TestBrowser
  ( discoverTestCases,
    loadTestExecution,
  )
import Types

-- | Initial window configuration
windowWidth, windowHeight :: Int
windowWidth = 1400
windowHeight = 900

windowDisplay :: Display
windowDisplay = InWindow "PostScript Dual-View GUI" (windowWidth, windowHeight) (50, 50)

backgroundColor :: Color
backgroundColor = greyN 0.15

defaultZoom :: Float
defaultZoom = 0.78

overlayBarColor :: Color
overlayBarColor = makeColor 0.08 0.08 0.08 0.90

-- | Position, color, and scale a Gloss text label
labelAt :: Float -> Float -> Color -> Float -> String -> Picture
labelAt x y col sc txt = Translate x y $ Color col $ Scale sc sc $ Text txt

main :: IO ()
main = do
  args <- getArgs
  let targetArg = listToMaybe args

  putStrLn "Scanning for PostScript test files..."
  cases <- discoverTestCases targetArg
  if null cases
    then do
      putStrLn "No PostScript (.ps) files found in search paths."
      exitFailure
    else do
      putStrLn $ "Discovered " ++ show (length cases) ++ " test cases."
      initialState <- initViewerState cases
      playIO
        windowDisplay
        backgroundColor
        20
        initialState
        renderWorld
        handleEvent
        stepWorld

-- | Initialize the viewer state with the first test case and trigger background evaluation
initViewerState :: [TestCase] -> IO ViewerState
initViewerState (firstCase : rest) = do
  mvar <- newEmptyMVar
  let tcName = testName firstCase
      st0 =
        ViewerState
          { testCases = firstCase : rest,
            activeIndex = 0,
            currentTestPages = [paperCanvas (loadingPlaceholder tcName)],
            pageIndex = 0,
            referencePages = [],
            panOffset = (0.0, 0.0),
            zoomScale = defaultZoom,
            isDragging = False,
            dragAnchor = (0.0, 0.0),
            statusMessage = "Initializing...",
            currentJobId = 0,
            activeWorkerTid = Nothing,
            asyncMVar = mvar
          }
  startBackgroundJob st0 0
initViewerState [] = error "initViewerState: empty test list"

-- | Start evaluating a test case in a background thread
startBackgroundJob :: ViewerState -> Int -> IO ViewerState
startBackgroundJob st rawIdx = do
  mapM_ killThread (activeWorkerTid st)
  _ <- tryTakeMVar (asyncMVar st)

  let total = length (testCases st)
      newIdx = (rawIdx `mod` total + total) `mod` total
      tc = testCases st !! newIdx
      name = testName tc
      newJobId = currentJobId st + 1
      (pW, pH) = pageDimensions
      loadingMsg = "Interpreting " ++ name ++ "..."

  pics <- mapM (\p -> loadReferencePicture p (pW - 20, pH - 20)) (refImagePaths tc)
  let processed = [paperCanvas (fromMaybe (missingImagePlaceholder name) mPic) | mPic <- pics]
      refPics = if null processed then [paperCanvas (missingImagePlaceholder name)] else processed

  let mvar = asyncMVar st
      psPath = psFilePath tc
  workerTid <- forkIO $ do
    res <- loadTestExecution psPath
    case res of
      Left err ->
        putMVar mvar (newJobId, Left err, "Error: " ++ take 60 err)
      Right psSt -> do
        let cmds = reverse (graphicCommands psSt)
            pages = compilePages cmds
        _ <- evaluate (foldr (seq . forcePicture) () pages)
        let msg = "OK (" ++ show (length cmds) ++ " drawing commands)"
        putMVar mvar (newJobId, Right pages, msg)

  pure
    st
      { activeIndex = newIdx,
        currentTestPages = [paperCanvas (loadingPlaceholder name)],
        pageIndex = 0,
        referencePages = refPics,
        statusMessage = loadingMsg,
        currentJobId = newJobId,
        activeWorkerTid = Just workerTid
      }

-- | Frame tick: checks for completed background evaluation results
stepWorld :: Float -> ViewerState -> IO ViewerState
stepWorld _ st = do
  mResult <- tryTakeMVar (asyncMVar st)
  case mResult of
    Just (jobId, result, status)
      | jobId == currentJobId st ->
          case result of
            Left err ->
              pure
                st
                  { currentTestPages = [paperCanvas (errorPlaceholder (testName (currentCase st)) err)],
                    statusMessage = status,
                    activeWorkerTid = Nothing
                  }
            Right pages ->
              pure
                st
                  { currentTestPages = pages,
                    pageIndex = 0,
                    statusMessage = status,
                    activeWorkerTid = Nothing
                  }
    _ -> pure st

-- | Top-level render loop: builds panels and overlays
renderWorld :: ViewerState -> IO Picture
renderWorld st = do
  let (px, py) = panOffset st
      zoom = zoomScale st

      (pW, _) = pageDimensions
      halfGap = 35.0
      leftX = -(pW / 2.0 + halfGap)
      rightX = pW / 2.0 + halfGap
      content =
        Pictures
          [ labeledPanel leftX ("REFERENCE: " ++ currentImageLabel st) (currentRefPicture st),
            labeledPanel rightX ("INTERPRETED: " ++ currentInterpLabel st) (currentInterpPicture st)
          ]

      labeledPanel x title pic =
        Pictures
          [ Translate x 0 pic,
            labelAt (x - 180) 415.0 (greyN 0.85) 0.14 title
          ]

      transformedContent = Translate px py $ Scale zoom zoom content
      overlays =
        [ renderHeaderOverlay st,
          renderFooterOverlay st
        ]

  pure $ Pictures (transformedContent : overlays)

-- | Top header bar displaying test index, name, and page counter
renderHeaderOverlay :: ViewerState -> Picture
renderHeaderOverlay st =
  let halfW = fromIntegral windowWidth / 2.0
      halfH = fromIntegral windowHeight / 2.0
      barY = halfH - 22.0
      total = length (testCases st)
      curr = activeIndex st + 1
      pageCount = totalPageCount st
      pageTxt =
        if pageCount > 1
          then "  [Page " ++ show (pageIndex st + 1) ++ "/" ++ show pageCount ++ " (Up / Down)]"
          else ""
      infoTxt = "[" ++ show curr ++ "/" ++ show total ++ "] " ++ currentTestName st ++ pageTxt ++ "  |  " ++ statusMessage st
   in Pictures
        [ Translate 0 barY $
            Color overlayBarColor $
              rectangleSolid (fromIntegral windowWidth) 44.0,
          labelAt (-halfW + 20) (barY - 6) white 0.13 infoTxt
        ]

-- | Bottom footer bar with keyboard shortcuts
renderFooterOverlay :: ViewerState -> Picture
renderFooterOverlay _st =
  let halfW = fromIntegral windowWidth / 2.0
      halfH = fromIntegral windowHeight / 2.0
      barY = -halfH + 18.0
      helpTxt = "[Left/Right]: Test  |  [Up/Down]: Page  |  [Drag/Wheel]: Pan/Zoom  |  [Space]: Reset  |  [R]: Reload  |  [Q/Esc]: Quit"
   in Pictures
        [ Translate 0 barY $
            Color overlayBarColor $
              rectangleSolid (fromIntegral windowWidth) 36.0,
          labelAt (-halfW + 20) (barY - 5) (greyN 0.75) 0.10 helpTxt
        ]

-- | Interactive event dispatcher
handleEvent :: Event -> ViewerState -> IO ViewerState
handleEvent event st = case event of
  -- Mouse Drag Pan
  EventKey (MouseButton LeftButton) Down _ (mx, my) ->
    pure st {isDragging = True, dragAnchor = (mx, my)}
  EventKey (MouseButton LeftButton) Up _ _ ->
    pure st {isDragging = False}
  EventMotion (mx, my) ->
    if isDragging st
      then do
        let (ax, ay) = dragAnchor st
            (px, py) = panOffset st
        pure st {panOffset = (px + mx - ax, py + my - ay), dragAnchor = (mx, my)}
      else pure st
  -- Mouse Wheel Zoom
  EventKey (MouseButton WheelUp) Down _ _ -> pure $ adjustZoom (* 1.15) st
  EventKey (MouseButton WheelDown) Down _ _ -> pure $ adjustZoom (/ 1.15) st
  -- Reset View
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (resetView st)
  EventKey (Char '0') Down _ _ -> pure (resetView st)
  -- Test Navigation (Left/Right arrows)
  EventKey (SpecialKey KeyRight) Down _ _ -> startBackgroundJob st (activeIndex st + 1)
  EventKey (SpecialKey KeyLeft) Down _ _ -> startBackgroundJob st (activeIndex st - 1)
  -- Page Navigation (Up/Down arrows)
  EventKey (SpecialKey KeyDown) Down _ _ -> nextPage st
  EventKey (SpecialKey KeyUp) Down _ _ -> prevPage st
  -- Reload
  EventKey (Char c) Down _ _ | c `elem` "rR" -> startBackgroundJob st (activeIndex st)
  -- Quit
  EventKey (Char c) Down _ _ | c `elem` "qQ" -> quitApp st
  EventKey (SpecialKey KeyEsc) Down _ _ -> quitApp st
  _ -> pure st

-- | Helper to adjust zoom scale clamped between 0.2 and 5.0
adjustZoom :: (Float -> Float) -> ViewerState -> ViewerState
adjustZoom f s = s {zoomScale = min 5.0 (max 0.2 (f (zoomScale s)))}

-- | Reset pan and zoom to initial defaults
resetView :: ViewerState -> ViewerState
resetView st = st {panOffset = (0.0, 0.0), zoomScale = defaultZoom}

-- | Total number of pages across interpreted and reference panels
totalPageCount :: ViewerState -> Int
totalPageCount st = max (length (currentTestPages st)) (length (referencePages st))

-- | Terminate background worker and quit application cleanly
quitApp :: ViewerState -> IO a
quitApp st = do
  mapM_ killThread (activeWorkerTid st)
  exitSuccess

-- | Step page index by delta, wrapping within available pages
stepPage :: Int -> ViewerState -> IO ViewerState
stepPage delta st =
  let total = max 1 (totalPageCount st)
      nextIdx = (pageIndex st + delta) `mod` total
   in pure st {pageIndex = nextIdx}

-- | Advances both reference and interpreted panels to the next page
nextPage :: ViewerState -> IO ViewerState
nextPage = stepPage 1

-- | Retreats both reference and interpreted panels to the previous page
prevPage :: ViewerState -> IO ViewerState
prevPage = stepPage (-1)

-- | Safely retrieves the page picture at the given index or returns fallback
getPageAt :: [Picture] -> Int -> Picture -> Picture
getPageAt [] _ fallback = fallback
getPageAt pages idx _ =
  let clamped = min (length pages - 1) (max 0 idx)
   in pages !! clamped

-- | Access the active interpreted page picture
currentInterpPicture :: ViewerState -> Picture
currentInterpPicture st =
  getPageAt
    (currentTestPages st)
    (pageIndex st)
    (paperCanvas (errorPlaceholder (currentTestName st) "No pages generated"))

-- | Access the active reference page picture
currentRefPicture :: ViewerState -> Picture
currentRefPicture st =
  getPageAt
    (referencePages st)
    (pageIndex st)
    (paperCanvas (missingImagePlaceholder (currentTestName st)))

-- | Loading placeholder displayed while background worker computes
loadingPlaceholder :: String -> Picture
loadingPlaceholder name =
  Pictures
    [ labelAt (-140) 20 (makeColor 0.2 0.6 1.0 1.0) 0.14 "Interpreting Script...",
      labelAt (-120) (-20) (greyN 0.4) 0.10 ("(" ++ name ++ ")")
    ]

-- | Error placeholder displayed if script execution fails
errorPlaceholder :: String -> String -> Picture
errorPlaceholder name err =
  Pictures
    [ labelAt (-140) 40 red 0.14 "Execution Error:",
      labelAt (-180) 0 (greyN 0.2) 0.09 (take 45 err),
      labelAt (-120) (-40) (greyN 0.5) 0.09 ("(" ++ name ++ ")")
    ]

-- | Current active TestCase.
currentCase :: ViewerState -> TestCase
currentCase st = testCases st !! activeIndex st

-- | Name of the active test case.
currentTestName :: ViewerState -> String
currentTestName st = testName (currentCase st)

-- | Format "(Page N)" when a document has multiple pages.
formatPageSuffix :: Int -> Int -> String
formatPageSuffix idx count =
  if count > 1 then " (Page " ++ show (idx + 1) ++ ")" else ""

-- | Label for the left reference image panel.
currentImageLabel :: ViewerState -> String
currentImageLabel st = case refImagePaths (currentCase st) of
  [] -> "None"
  paths@(firstP : _) ->
    let idx = pageIndex st
        p = if idx < length paths then paths !! idx else firstP
     in takeFileName p ++ formatPageSuffix idx (length paths)

-- | Force a Gloss Picture tree to normal form so background threads complete construction off the UI thread
forcePicture :: Picture -> ()
forcePicture (Pictures ps) = foldr (seq . forcePicture) () ps
forcePicture (Color _ p) = forcePicture p
forcePicture (Translate _ _ p) = forcePicture p
forcePicture (Rotate _ p) = forcePicture p
forcePicture (Scale _ _ p) = forcePicture p
forcePicture (Line pts) = forcePoints pts
forcePicture (Polygon pts) = forcePoints pts
forcePicture (Text s) = length s `seq` ()
forcePicture _ = ()

forcePoints :: [Point] -> ()
forcePoints = foldr (\(x, y) acc -> x `seq` y `seq` acc) ()

-- | Label for the right interpreted PostScript panel.
currentInterpLabel :: ViewerState -> String
currentInterpLabel st =
  let base = takeFileName (psFilePath (currentCase st))
   in base ++ formatPageSuffix (pageIndex st) (length (currentTestPages st))
