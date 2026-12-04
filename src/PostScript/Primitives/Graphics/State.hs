-- PostScript graphics state, color, stroke styling, clipping, and painting operators.
module PostScript.Primitives.Graphics.State
  ( psGsave,
    psGrestore,
    psGrestoreall,
    psSave,
    psRestore,
    psSetrgbcolor,
    psSetgray,
    psSetcmykcolor,
    psSethsbcolor,
    psCurrentrgbcolor,
    psCurrentgray,
    psCurrentlinewidth,
    psCurrentmiterlimit,
    psSetlinewidth,
    psSetlinecap,
    psSetlinejoin,
    psSetmiterlimit,
    psSetdash,
    psStroke,
    psFill,
    psEofill,
    psClip,
    psEoclip,
    psInitclip,
    psShowpage,
  )
where

import Control.Monad.State.Strict (get, gets, modify, put)
import Data.Map.Strict qualified as Map
import PostScript.Environment (modifyGState, pop, popNum, push, toDouble)
import PostScript.Primitives.Graphics.Render
  ( renderFillToSVG,
    renderStrokeToSVG,
  )
import PostScript.Types
  ( GraphicCommand (..),
    GraphicsState (..),
    Interpreter,
    Object (..),
    PSState (..),
    PathSegment (..),
  )

-- | Clamp a color channel to [0, 1].
clamp01 :: Double -> Double
clamp01 x = max 0.0 (min 1.0 x)

-- Graphics state stack

-- 'gsave': push copy of GraphicsState onto gStateStack (does NOT save dict/array heaps)
psGsave :: Interpreter ()
psGsave = modify (\s -> s {gStateStack = gState s : gStateStack s})

-- 'grestore': pop and restore previous GraphicsState from gStateStack
psGrestore :: Interpreter ()
psGrestore = do
  st <- get
  case gStateStack st of
    (g : gs) -> put (st {gState = g, gStateStack = gs})
    [] -> return ()

-- 'grestoreall': restore bottom-most GraphicsState
psGrestoreall :: Interpreter ()
psGrestoreall = do
  st <- get
  case reverse (gStateStack st) of
    (bottom : _) -> put (st {gState = bottom, gStateStack = []})
    [] -> return ()

-- 'save': -> save (O(1) VM snapshot of dictHeap, arrayHeap, gState; does NOT snapshot operandStack)
psSave :: Interpreter ()
psSave = do
  st <- get
  let sid = nextId st
  modify
    ( \s ->
        s
          { nextId = sid + 1,
            saveSnapshots = (sid, dictHeap s, arrayHeap s, gState s) : saveSnapshots s,
            gStateStack = gState s : gStateStack s
          }
    )
  push (PSSave sid)

-- 'restore': save restore -> (restores VM state snapshot)
psRestore :: Interpreter ()
psRestore = do
  tok <- pop
  let mSid = case tok of
        PSSave sid -> Just sid
        PSInteger sid -> Just sid
        _ -> Nothing
  case mSid of
    Just sid -> do
      st <- get
      case dropWhile (\(i, _, _, _) -> i /= sid) (saveSnapshots st) of
        ((_, dHeap, aHeap, gs) : rest) ->
          put
            ( st
                { dictHeap = dHeap,
                  arrayHeap = aHeap,
                  gState = gs,
                  saveSnapshots = rest
                }
            )
        [] -> case gStateStack st of
          (g : gs) -> put (st {gState = g, gStateStack = gs})
          [] -> return ()
    Nothing -> error "restore expected save object"

-- Color operators

-- 'setrgbcolor': r g b setrgbcolor -> set current stroke/fill color
psSetrgbcolor :: Interpreter ()
psSetrgbcolor = do
  b <- popNum
  g <- popNum
  r <- popNum
  modifyGState (\gs -> gs {rgbColor = (clamp01 r, clamp01 g, clamp01 b)})

-- 'setgray': gray setgray -> set grayscale color (0=black, 1=white)
psSetgray :: Interpreter ()
psSetgray = do
  g <- popNum
  let c = clamp01 g
  modifyGState (\gs -> gs {rgbColor = (c, c, c)})

-- 'setcmykcolor': c m y k setcmykcolor -> convert CMYK to RGB and set color
psSetcmykcolor :: Interpreter ()
psSetcmykcolor = do
  k <- popNum
  y <- popNum
  m <- popNum
  c <- popNum
  let r = clamp01 ((1.0 - c) * (1.0 - k))
      g = clamp01 ((1.0 - m) * (1.0 - k))
      b = clamp01 ((1.0 - y) * (1.0 - k))
  modifyGState (\gs -> gs {rgbColor = (r, g, b)})

-- 'sethsbcolor': h s b sethsbcolor -> convert HSB to RGB and set color
psSethsbcolor :: Interpreter ()
psSethsbcolor = do
  b <- popNum
  s <- popNum
  h <- popNum
  let rgb = hsbToRgb (clamp01 h) (clamp01 s) (clamp01 b)
  modifyGState (\gs -> gs {rgbColor = rgb})

-- | Convert HSB (hue, saturation, brightness) to RGB, all in [0, 1].
hsbToRgb :: Double -> Double -> Double -> (Double, Double, Double)
hsbToRgb h s v
  | s <= 0.0 = (v, v, v)
  | otherwise =
      let h6 = (h - fromIntegral (floor h :: Int)) * 6.0
          i = floor h6 :: Int
          f = h6 - fromIntegral i
          p = v * (1.0 - s)
          q = v * (1.0 - s * f)
          t = v * (1.0 - s * (1.0 - f))
       in case i `mod` 6 of
            0 -> (v, t, p)
            1 -> (q, v, p)
            2 -> (p, v, t)
            3 -> (p, q, v)
            4 -> (t, p, v)
            _ -> (v, p, q)

-- State queries

-- 'currentrgbcolor': -> r g b (push current color components)
psCurrentrgbcolor :: Interpreter ()
psCurrentrgbcolor = do
  (r, g, b) <- gets (rgbColor . gState)
  push (PSReal r) >> push (PSReal g) >> push (PSReal b)

-- 'currentgray': -> gray (push current gray value)
psCurrentgray :: Interpreter ()
psCurrentgray = do
  (r, g, b) <- gets (rgbColor . gState)
  let gray = 0.3 * r + 0.59 * g + 0.11 * b
  push (PSReal gray)

-- | Push a Double field from the current GraphicsState.
pushGStateReal :: (GraphicsState -> Double) -> Interpreter ()
pushGStateReal f = gets (f . gState) >>= push . PSReal

-- | Pop a number and round it to an Int for cap/join settings.
popIntRounded :: String -> Interpreter Int
popIntRounded opName =
  pop >>= \case
    PSInteger n -> return n
    PSReal r -> return (round r)
    _ -> error ("typecheck: expected integer for " ++ opName)

-- 'currentlinewidth': -> width (push current line width)
psCurrentlinewidth :: Interpreter ()
psCurrentlinewidth = pushGStateReal lineWidth

-- Stroke styling

-- 'setlinewidth': width setlinewidth -> set line width
psSetlinewidth :: Interpreter ()
psSetlinewidth = do
  w <- popNum
  modifyGState (\gs -> gs {lineWidth = max 0.0 w})

-- 'setlinecap': int setlinecap -> 0=butt, 1=round, 2=square
psSetlinecap :: Interpreter ()
psSetlinecap = do
  c <- popIntRounded "setlinecap"
  modifyGState (\gs -> gs {lineCap = c})

-- 'setlinejoin': int setlinejoin -> 0=miter, 1=round, 2=bevel
psSetlinejoin :: Interpreter ()
psSetlinejoin = do
  j <- popIntRounded "setlinejoin"
  modifyGState (\gs -> gs {lineJoin = j})

-- 'setmiterlimit': limit setmiterlimit -> set miter limit
psSetmiterlimit :: Interpreter ()
psSetmiterlimit = do
  lim <- popNum
  modifyGState (\gs -> gs {miterLimit = max 1.0 lim})

-- 'currentmiterlimit': -> limit (push current miter limit)
psCurrentmiterlimit :: Interpreter ()
psCurrentmiterlimit = pushGStateReal miterLimit

-- 'setdash': array offset setdash -> set dash pattern
psSetdash :: Interpreter ()
psSetdash = do
  offset <- popNum
  arrObj <- pop
  dashes <- case arrObj of
    PSArray aid -> do
      heap <- gets arrayHeap
      case Map.lookup aid heap of
        Just objs -> mapM (maybe (error "typecheck: dash pattern elements must be numbers") pure . toDouble) objs
        Nothing -> return []
    _ -> error "typecheck: expected array for setdash"
  modifyGState (\gs -> gs {dashArray = dashes, dashOffset = offset})

-- Painting & rendering actions

-- Helper for painting actions: records both SVG and internal GraphicCommand, then clears path
recordDrawAction :: (GraphicsState -> [PathSegment] -> (String, GraphicCommand)) -> Interpreter ()
recordDrawAction makeAction = do
  gs <- gets gState
  let path = reverse (currentPath gs)
  if null path
    then return ()
    else do
      let (svgElem, cmd) = makeAction gs path
      modify $ \s ->
        s
          { canvasElements = svgElem : canvasElements s,
            graphicCommands = cmd : graphicCommands s
          }
  modifyGState (\s -> s {currentPath = [], currentPoint = Nothing})

-- 'stroke': draw outlines of currentPath to canvas and clear path
psStroke :: Interpreter ()
psStroke = recordDrawAction $ \gs path ->
  (renderStrokeToSVG gs path, DrawStroke gs path)

-- 'fill': fill interior of currentPath using nonzero winding number rule and clear path
psFill :: Interpreter ()
psFill = recordDrawAction $ \gs path ->
  (renderFillToSVG gs False path, DrawFill gs False path)

-- 'eofill': fill interior of currentPath using even-odd rule and clear path
psEofill :: Interpreter ()
psEofill = recordDrawAction $ \gs path ->
  (renderFillToSVG gs True path, DrawFill gs True path)

-- 'clip': set clipPath from currentPath (NOTE: currentPath is retained, not cleared)
psClip :: Interpreter ()
psClip = modifyGState $ \gs ->
  case currentPath gs of
    [] -> gs
    segs -> gs {clipPath = Just (reverse segs)}

-- 'eoclip': intersect clipping path with currentPath (evenodd rule, path retained)
psEoclip :: Interpreter ()
psEoclip = psClip

-- 'initclip': reset clipping path to default page boundary
psInitclip :: Interpreter ()
psInitclip = modifyGState $ \gs -> gs {clipPath = Nothing}

-- 'showpage': flush canvas to output and reset page
psShowpage :: Interpreter ()
psShowpage = do
  modify (\s -> s {graphicCommands = DrawPage : graphicCommands s})
  modifyGState (\gs -> gs {currentPath = [], currentPoint = Nothing})
