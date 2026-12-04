-- Arithmetic, rounding, trig, random, and numeric conversion operators.
module PostScript.Primitives.Math
  ( psAdd,
    psSub,
    psMul,
    psDiv,
    psIdiv,
    psMod,
    psNeg,
    psAbs,
    psCeiling,
    psFloor,
    psRound,
    psTruncate,
    psCvi,
    psCvr,
    psRand,
    psSrand,
    psRrand,
    psUsertime,
    psSqrt,
    psAtan,
    psCos,
    psSin,
    psExp,
    psLn,
    psLog,
  )
where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Strict (gets, modify)
import Data.Bits (shiftL, shiftR, xor, (.&.))
import Data.Word (Word32)
import PostScript.Environment (pop, push, toDouble)
import PostScript.Types
import System.CPUTime (getCPUTime)

-- Shared binary numeric operation (preserves PSInteger when both operands are integers)
binaryNumOp :: (Int -> Int -> Int) -> (Double -> Double -> Double) -> String -> Interpreter ()
binaryNumOp opInt opReal opName = do
  b <- pop
  a <- pop
  case (a, b) of
    (PSInteger x, PSInteger y) -> push (PSInteger (opInt x y))
    _ -> case (toDouble a, toDouble b) of
      (Just x, Just y) -> push (PSReal (opReal x y))
      _ -> error ("Type error: arguments must be numbers in " ++ opName)

-- Shared unary numeric operation (preserves PSInteger / PSReal)
unaryNumOp :: (Int -> Int) -> (Double -> Double) -> String -> Interpreter ()
unaryNumOp opInt opReal opName =
  pop >>= \case
    PSInteger n -> push (PSInteger (opInt n))
    PSReal r -> push (PSReal (opReal r))
    _ -> error ("Type error: argument must be a number in " ++ opName)

-- Shared rounding operation returning PSReal
roundNumOp :: (Double -> Integer) -> String -> Interpreter ()
roundNumOp op opName =
  pop >>= \val -> case toDouble val of
    Just r -> push (PSReal (fromIntegral (op r)))
    Nothing -> error ("Type error: argument must be a number in " ++ opName)

-- Shared trigonometric operation in degrees with 1e-12 zero-snapping
trigOp :: (Double -> Double) -> String -> Interpreter ()
trigOp op opName =
  pop >>= \val -> case toDouble val of
    Just deg ->
      let res = op (deg * pi / 180.0)
          clean = if abs res < 1e-12 then 0.0 else res
       in push (PSReal clean)
    Nothing -> error ("Type error: argument must be a number in " ++ opName)

-- Shared logarithm operation with positive-domain check
logOp :: (Double -> Double) -> String -> Interpreter ()
logOp op opName =
  pop >>= \val -> case toDouble val of
    Just r
      | r <= 0.0 -> error ("Cannot " ++ opName ++ " a non-positive number")
      | otherwise -> push (PSReal (op r))
    Nothing -> error ("Type error: argument must be a number in " ++ opName)

-- 'add': num1 num2 add -> sum
psAdd :: Interpreter ()
psAdd = binaryNumOp (+) (+) "add"

-- 'sub': num1 num2 sub -> difference (num1 - num2)
psSub :: Interpreter ()
psSub = binaryNumOp (-) (-) "sub"

-- 'mul': num1 num2 mul -> product
psMul :: Interpreter ()
psMul = binaryNumOp (*) (*) "mul"

--  'div': num1 num2 div -> quotient (always yields a real in PostScript)
psDiv :: Interpreter ()
psDiv = do
  b <- pop
  a <- pop
  case (toDouble a, toDouble b) of
    (Just _, Just 0.0) -> error "Division by zero"
    (Just x, Just y) -> push (PSReal (x / y))
    _ -> error "Type error: arguments must be numbers in div"

-- 'idiv': int1 int2 idiv -> integer quotient (truncates toward zero via quot, per PLRM)
psIdiv :: Interpreter ()
psIdiv = do
  b <- pop
  a <- pop
  case (a, b) of
    (_, PSInteger 0) -> error "Division by zero"
    (PSInteger x, PSInteger y) -> push (PSInteger (x `quot` y))
    _ -> error "Type error: arguments must be numbers in idiv"

-- 'mod': int1 int2 mod -> remainder (sign matches dividend via rem, per PLRM)
psMod :: Interpreter ()
psMod = do
  b <- pop
  a <- pop
  case (a, b) of
    (_, PSInteger 0) -> error "Undefinedresult: modulo by zero"
    (PSInteger x, PSInteger y) -> push (PSInteger (x `rem` y))
    _ -> error "Type error: arguments must be numbers in mod"

-- 'neg': num1 neg -> -num1
psNeg :: Interpreter ()
psNeg = unaryNumOp negate negate "neg"

-- 'abs': num1 abs -> |num1|
psAbs :: Interpreter ()
psAbs = unaryNumOp abs abs "abs"

-- 'ceiling': num1 ceiling -> least integer >= num1 (as real)
psCeiling :: Interpreter ()
psCeiling = roundNumOp ceiling "ceiling"

-- 'floor': num1 floor -> greatest integer <= num1 (as real)
psFloor :: Interpreter ()
psFloor = roundNumOp floor "floor"

-- 'round': num1 round -> nearest integer (as real, greater of two if tied)
psRound :: Interpreter ()
psRound = roundNumOp (floor . (+ 0.5)) "round"

-- 'truncate': num1 truncate -> integer part truncated toward zero (as real)
psTruncate :: Interpreter ()
psTruncate = roundNumOp truncate "truncate"

-- 'sqrt': num1 sqrt -> square root
psSqrt :: Interpreter ()
psSqrt = do
  val <- pop
  case toDouble val of
    Just r
      | r < 0.0 -> error "Cannot sqrt a negative number"
      | otherwise -> push (PSReal (sqrt r))
    Nothing -> error "Type error: argument must be a number in sqrt"

-- 'atan': num den atan -> angle in degrees in range [0, 360)
psAtan :: Interpreter ()
psAtan = do
  denObj <- pop
  numObj <- pop
  case (toDouble numObj, toDouble denObj) of
    (Just y, Just x) -> do
      let rad = atan2 y x
          deg = rad * 180.0 / pi
          normalized = if deg < 0 then deg + 360.0 else deg
      push (PSReal normalized)
    _ -> error "Type error: arguments must be numbers in atan"

-- 'cos': angle(deg) cos -> cosine (snaps |x| < 1e-12 to 0.0 to avoid pi rounding noise)
psCos :: Interpreter ()
psCos = trigOp cos "cos"

-- 'sin': angle(deg) sin -> sine (snaps |x| < 1e-12 to 0.0 to avoid pi rounding noise)
psSin :: Interpreter ()
psSin = trigOp sin "sin"

-- 'exp': base exp -> base^exp
psExp :: Interpreter ()
psExp = do
  expObj <- pop
  baseObj <- pop
  case (toDouble baseObj, toDouble expObj) of
    (Just b, Just e) -> push (PSReal (b ** e))
    _ -> error "Type error: arguments must be numbers in exp"

-- 'ln': num ln -> natural log
psLn :: Interpreter ()
psLn = logOp log "ln"

-- 'log': num log -> log base 10
psLog :: Interpreter ()
psLog = logOp (logBase 10.0) "log"

-- 'cvi': num | string cvi -> int (truncate toward zero or parse integer)
psCvi :: Interpreter ()
psCvi =
  pop >>= \case
    PSInteger n -> push (PSInteger n)
    PSReal r -> push (PSInteger (truncate r))
    PSString s -> case reads s :: [(Int, String)] of
      [(n, "")] -> push (PSInteger n)
      _ -> case reads s :: [(Double, String)] of
        [(d, "")] -> push (PSInteger (truncate d))
        _ -> error "typecheck: cvi string parse error"
    _ -> error "typecheck: cvi expected number or string"

-- 'cvr': num | string cvr -> real
psCvr :: Interpreter ()
psCvr =
  pop >>= \case
    PSInteger n -> push (PSReal (fromIntegral n))
    PSReal r -> push (PSReal r)
    PSString s -> case reads s :: [(Double, String)] of
      [(d, "")] -> push (PSReal d)
      _ -> case reads s :: [(Int, String)] of
        [(n, "")] -> push (PSReal (fromIntegral n))
        _ -> error "typecheck: cvr string parse error"
    _ -> error "typecheck: cvr expected number or string"

-- 'rand': -> int (pseudo-random integer in range [0, 2^31-1])
psRand :: Interpreter ()
psRand = do
  s <- gets randSeed
  let w0 = fromIntegral (if s <= 0 then 1 else s) :: Word32
      w1 = w0 `xor` (w0 `shiftL` 13)
      w2 = w1 `xor` (w1 `shiftR` 17)
      w3 = w2 `xor` (w2 `shiftL` 5)
      next = fromIntegral (w3 .&. 0x7fffffff)
  modify (\st -> st {randSeed = next})
  push (PSInteger next)

-- 'srand': int srand -> (seed pseudo-random generator)
psSrand :: Interpreter ()
psSrand = do
  seed <-
    pop >>= \case
      PSInteger n -> return (n `mod` 2147483648)
      _ -> error "typecheck: srand expected integer"
  modify (\st -> st {randSeed = seed})

-- 'rrand': -> int (current random seed)
psRrand :: Interpreter ()
psRrand = do
  seed <- gets randSeed
  push (PSInteger seed)

-- 'usertime': -> int (CPU time in milliseconds)
psUsertime :: Interpreter ()
psUsertime = do
  t <- liftIO getCPUTime
  push (PSInteger (fromIntegral (t `div` 1000000000)))