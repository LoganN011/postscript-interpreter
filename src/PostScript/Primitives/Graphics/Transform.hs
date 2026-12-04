-- 2D affine matrix operations and PostScript coordinate transform operators.
module PostScript.Primitives.Graphics.Transform
  ( psTranslate,
    psRotate,
    psScale,
    psConcat,
    psMatrix,
    psSetmatrix,
    psCurrentmatrix,
    psDefaultmatrix,
    psIdentmatrix,
    psConcatmatrix,
    psInvertmatrix,
    psTransform,
    psItransform,
    psDtransform,
    psIdtransform,
    psInitmatrix,
    multiplyMatrix,
    transformPoint,
    invertMatrix,
  )
where

import Control.Monad.State.Strict (gets, modify)
import Data.Map.Strict qualified as Map
import PostScript.Environment (modifyGState, newArray, peek, pop, popNum, push, toDouble)
import PostScript.Types
  ( GraphicsState (..),
    Interpreter,
    Matrix,
    Object (..),
    PSState (..),
    identityMatrix,
  )

matrixToObjects :: Matrix -> [Object]
matrixToObjects (a, b, c, d, tx, ty) =
  [PSReal a, PSReal b, PSReal c, PSReal d, PSReal tx, PSReal ty]

objectsToMatrix :: [Object] -> Maybe Matrix
objectsToMatrix [o1, o2, o3, o4, o5, o6] = do
  a <- toDouble o1
  b <- toDouble o2
  c <- toDouble o3
  d <- toDouble o4
  tx <- toDouble o5
  ty <- toDouble o6
  Just (a, b, c, d, tx, ty)
objectsToMatrix _ = Nothing

popMatrix :: Interpreter (Int, Matrix)
popMatrix = do
  obj <- pop
  case obj of
    PSArray aid -> do
      heap <- gets arrayHeap
      case Map.lookup aid heap of
        Just elems -> case objectsToMatrix elems of
          Just m -> return (aid, m)
          Nothing -> error "typecheck: array is not a 6-element numeric matrix"
        Nothing -> error "undefined: array not found on heap"
    _ -> error "typecheck: expected matrix array"

popDestArray :: Interpreter Int
popDestArray =
  pop >>= \case
    PSArray aid -> do
      heap <- gets arrayHeap
      case Map.lookup aid heap of
        Just elems
          | length elems >= 6 -> return aid
          | otherwise -> error "rangecheck: matrix array must have length >= 6"
        Nothing -> error "undefined: array not found on heap"
    _ -> error "typecheck: expected matrix array"

writeMatrixArray :: Int -> Matrix -> Interpreter ()
writeMatrixArray aid m =
  modify (\s -> s {arrayHeap = Map.insert aid (matrixToObjects m) (arrayHeap s)})

-- 'matrix': -> [1 0 0 1 0 0] (push new identity matrix array)
psMatrix :: Interpreter ()
psMatrix = newArray (matrixToObjects identityMatrix) >>= push

-- 'initmatrix': -> - (reset CTM to identity)
psInitmatrix :: Interpreter ()
psInitmatrix = modifyGState (\gs -> gs {ctm = identityMatrix})

writeMatrixToArg :: Matrix -> Interpreter ()
writeMatrixToArg m = do
  aid <- popDestArray
  writeMatrixArray aid m
  push (PSArray aid)

-- 'defaultmatrix': matrix -> matrix
psDefaultmatrix :: Interpreter ()
psDefaultmatrix = writeMatrixToArg identityMatrix

-- 'identmatrix': matrix -> matrix
psIdentmatrix :: Interpreter ()
psIdentmatrix = writeMatrixToArg identityMatrix

-- 'currentmatrix': matrix -> matrix
psCurrentmatrix :: Interpreter ()
psCurrentmatrix = gets (ctm . gState) >>= writeMatrixToArg

-- 'setmatrix': matrix -> -
psSetmatrix :: Interpreter ()
psSetmatrix = do
  (_, m) <- popMatrix
  modifyGState (\gs -> gs {ctm = m})

-- 'concat': matrix -> -
psConcat :: Interpreter ()
psConcat = do
  (_, m) <- popMatrix
  modifyGState (\gs -> gs {ctm = multiplyMatrix m (ctm gs)})

-- 'concatmatrix': m1 m2 m3 -> m3 (m3 = m1 * m2)
psConcatmatrix :: Interpreter ()
psConcatmatrix = do
  aid3 <- popDestArray
  (_, m2) <- popMatrix
  (_, m1) <- popMatrix
  let mRes = multiplyMatrix m1 m2
  writeMatrixArray aid3 mRes
  push (PSArray aid3)

-- 'invertmatrix': m1 m2 -> m2
psInvertmatrix :: Interpreter ()
psInvertmatrix = do
  aid2 <- popDestArray
  (_, m1) <- popMatrix
  case invertMatrix m1 of
    Just mInv -> do
      writeMatrixArray aid2 mInv
      push (PSArray aid2)
    Nothing -> error "undefinedresult: singular matrix in invertmatrix"

applyOrWriteMatrix :: Interpreter Matrix -> Interpreter ()
applyOrWriteMatrix popMat =
  peek >>= \case
    PSArray _ -> do
      aid <- popDestArray
      mat <- popMat
      writeMatrixArray aid mat
      push (PSArray aid)
    _ -> do
      mat <- popMat
      modifyGState (\gs -> gs {ctm = multiplyMatrix mat (ctm gs)})

-- 'translate': tx ty -> - OR tx ty matrix -> matrix
psTranslate :: Interpreter ()
psTranslate = applyOrWriteMatrix $ do
  ty <- popNum
  tx <- popNum
  pure (1.0, 0.0, 0.0, 1.0, tx, ty)

-- 'scale': sx sy -> - OR sx sy matrix -> matrix
psScale :: Interpreter ()
psScale = applyOrWriteMatrix $ do
  sy <- popNum
  sx <- popNum
  pure (sx, 0.0, 0.0, sy, 0.0, 0.0)

-- 'rotate': angle -> - OR angle matrix -> matrix
psRotate :: Interpreter ()
psRotate = applyOrWriteMatrix $ do
  deg <- popNum
  let rad = deg * pi / 180.0
      c = cos rad
      s = sin rad
  pure (c, s, -s, c, 0.0, 0.0)

-- Helper to pop point and optional matrix for projection operators
popPointWithMatrix :: Interpreter ((Double, Double), Matrix)
popPointWithMatrix = do
  top <- peek
  case top of
    PSArray _ -> do
      (_, m) <- popMatrix
      y <- popNum
      x <- popNum
      return ((x, y), m)
    _ -> do
      m <- gets (ctm . gState)
      y <- popNum
      x <- popNum
      return ((x, y), m)

-- 'transform': x y -> x' y' OR x y matrix -> x' y'
psTransform :: Interpreter ()
psTransform = do
  (pt, m) <- popPointWithMatrix
  let (x', y') = transformPoint m pt
  push (PSReal x') >> push (PSReal y')

-- 'itransform': x' y' -> x y OR x' y' matrix -> x y
psItransform :: Interpreter ()
psItransform = do
  (pt, m) <- popPointWithMatrix
  case invertMatrix m of
    Just mInv -> do
      let (x, y) = transformPoint mInv pt
      push (PSReal x) >> push (PSReal y)
    Nothing -> error "undefinedresult: singular matrix in itransform"

pushDelta :: Matrix -> (Double, Double) -> Interpreter ()
pushDelta (a, b, c, d, _, _) (dx, dy) =
  push (PSReal (a * dx + c * dy)) >> push (PSReal (b * dx + d * dy))

-- 'dtransform': dx dy -> dx' dy' OR dx dy matrix -> dx' dy'
psDtransform :: Interpreter ()
psDtransform = do
  (dpt, m) <- popPointWithMatrix
  pushDelta m dpt

-- 'idtransform': dx' dy' -> dx dy OR dx' dy' matrix -> dx dy
psIdtransform :: Interpreter ()
psIdtransform = do
  (dpt, m) <- popPointWithMatrix
  case invertMatrix m of
    Just mInv -> pushDelta mInv dpt
    Nothing -> error "undefinedresult: singular matrix in idtransform"

-- | Multiply two 2D affine matrices (m1 * m2).
multiplyMatrix :: Matrix -> Matrix -> Matrix
multiplyMatrix (a1, b1, c1, d1, tx1, ty1) (a2, b2, c2, d2, tx2, ty2) =
  ( a1 * a2 + b1 * c2,
    a1 * b2 + b1 * d2,
    c1 * a2 + d1 * c2,
    c1 * b2 + d1 * d2,
    tx1 * a2 + ty1 * c2 + tx2,
    tx1 * b2 + ty1 * d2 + ty2
  )

-- | Apply an affine matrix to a 2D point.
transformPoint :: Matrix -> (Double, Double) -> (Double, Double)
transformPoint (a, b, c, d, tx, ty) (x, y) =
  (a * x + c * y + tx, b * x + d * y + ty)

-- | Invert a 2D affine matrix, returning Nothing if singular.
invertMatrix :: Matrix -> Maybe Matrix
invertMatrix (a, b, c, d, tx, ty)
  | abs det < 1e-12 = Nothing
  | otherwise =
      Just
        ( d / det,
          (-b) / det,
          (-c) / det,
          a / det,
          (c * ty - d * tx) / det,
          (b * tx - a * ty) / det
        )
  where
    det = a * d - b * c
