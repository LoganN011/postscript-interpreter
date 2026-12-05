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

import Control.Applicative ((<|>))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Strict (gets, modify)
import Data.Bits (shiftL, shiftR, xor, (.&.))
import Data.Word (Word32)
import PostScript.Environment (pop, push, toDouble)
import PostScript.Types
import System.CPUTime (getCPUTime)
import Text.Read (readMaybe)

-- Binary numeric op; stays PSInteger only when both operands are integers.
binaryNumOp :: (Int -> Int -> Int) -> (Double -> Double -> Double) -> String -> Interpreter ()
binaryNumOp opInt opReal opName = do
  b <- pop
  a <- pop
  case (a, b) of
    (PSInteger x, PSInteger y) -> push (PSInteger (opInt x y))
    _ -> case (toDouble a, toDouble b) of
      (Just x, Just y) -> push (PSReal (opReal x y))
      _ -> error ("Type error: arguments must be numbers in " ++ opName)

-- Unary numeric op preserving PSInteger/PSReal.
unaryNumOp :: (Int -> Int) -> (Double -> Double) -> String -> Interpreter ()
unaryNumOp opInt opReal opName =
  pop >>= \case
    PSInteger n -> push (PSInteger (opInt n))
    PSReal r -> push (PSReal (opReal r))
    _ -> error ("Type error: argument must be a number in " ++ opName)

-- Rounding op (always returns PSReal per PLRM).
roundNumOp :: (Double -> Integer) -> String -> Interpreter ()
roundNumOp op opName =
  pop >>= \val -> case toDouble val of
    Just r -> push (PSReal (fromIntegral (op r)))
    Nothing -> error ("Type error: argument must be a number in " ++ opName)

-- Snap |res| < 1e-12 to 0.0 to avoid pi rounding noise
trigOp :: (Double -> Double) -> String -> Interpreter ()
trigOp op opName =
  pop >>= \val -> case toDouble val of
    Just deg ->
      let res = op (deg * pi / 180.0)
          clean = if abs res < 1e-12 then 0.0 else res
       in push (PSReal clean)
    Nothing -> error ("Type error: argument must be a number in " ++ opName)

-- Logarithm op with positive-domain check.
logOp :: (Double -> Double) -> String -> Interpreter ()
logOp op opName =
  pop >>= \val -> case toDouble val of
    Just r
      | r <= 0.0 -> error ("Cannot " ++ opName ++ " a non-positive number")
      | otherwise -> push (PSReal (op r))
    Nothing -> error ("Type error: argument must be a number in " ++ opName)

-- Integer division/modulo helper checking for zero divisor.
intDivOp :: (Int -> Int -> Int) -> String -> Interpreter ()
intDivOp op opName = do
  b <- pop
  a <- pop
  case (a, b) of
    (_, PSInteger 0) -> error ("Division by zero in " ++ opName)
    (PSInteger x, PSInteger y) -> push (PSInteger (x `op` y))
    _ -> error ("Type error: arguments must be integers in " ++ opName)

psAdd, psSub, psMul :: Interpreter ()
psAdd = binaryNumOp (+) (+) "add"
psSub = binaryNumOp (-) (-) "sub"
psMul = binaryNumOp (*) (*) "mul"

-- Floating-point division (always returns PSReal per PLRM).
psDiv :: Interpreter ()
psDiv = do
  b <- pop
  a <- pop
  case (toDouble a, toDouble b) of
    (Just _, Just 0.0) -> error "Division by zero"
    (Just x, Just y) -> push (PSReal (x / y))
    _ -> error "Type error: arguments must be numbers in div"

-- PLRM: idiv truncates toward zero (quot) and mod takes the dividend's sign (rem)
psIdiv, psMod :: Interpreter ()
psIdiv = intDivOp quot "idiv"
psMod = intDivOp rem "mod"

psNeg, psAbs :: Interpreter ()
psNeg = unaryNumOp negate negate "neg"
psAbs = unaryNumOp abs abs "abs"

psCeiling, psFloor, psRound, psTruncate :: Interpreter ()
psCeiling = roundNumOp ceiling "ceiling"
psFloor = roundNumOp floor "floor"
psRound = roundNumOp (floor . (+ 0.5)) "round"
psTruncate = roundNumOp truncate "truncate"

psSqrt :: Interpreter ()
psSqrt = do
  val <- pop
  case toDouble val of
    Just r
      | r < 0.0 -> error "Cannot sqrt a negative number"
      | otherwise -> push (PSReal (sqrt r))
    Nothing -> error "Type error: argument must be a number in sqrt"

-- Returns angle in degrees in [0, 360)
psAtan :: Interpreter ()
psAtan = do
  denObj <- pop
  numObj <- pop
  case (toDouble numObj, toDouble denObj) of
    (Just y, Just x) -> do
      let deg = atan2 y x * 180.0 / pi
      push (PSReal (if deg < 0 then deg + 360.0 else deg))
    _ -> error "Type error: arguments must be numbers in atan"

psCos, psSin :: Interpreter ()
psCos = trigOp cos "cos"
psSin = trigOp sin "sin"

psExp :: Interpreter ()
psExp = do
  expObj <- pop
  baseObj <- pop
  case (toDouble baseObj, toDouble expObj) of
    (Just b, Just e) -> push (PSReal (b ** e))
    _ -> error "Type error: arguments must be numbers in exp"

psLn, psLog :: Interpreter ()
psLn = logOp log "ln"
psLog = logOp (logBase 10.0) "log"

-- Convert number or numeric string to PSInteger (truncating toward zero).
psCvi :: Interpreter ()
psCvi =
  pop >>= \case
    PSInteger n -> push (PSInteger n)
    PSReal r -> push (PSInteger (truncate r))
    PSString s -> case readMaybe s <|> (truncate <$> (readMaybe s :: Maybe Double)) of
      Just n -> push (PSInteger n)
      Nothing -> error "typecheck: cvi string parse error"
    _ -> error "typecheck: cvi expected number or string"

-- Convert number or numeric string to PSReal.
psCvr :: Interpreter ()
psCvr =
  pop >>= \case
    PSInteger n -> push (PSReal (fromIntegral n))
    PSReal r -> push (PSReal r)
    PSString s -> case (readMaybe s :: Maybe Double) <|> (fromIntegral <$> (readMaybe s :: Maybe Int)) of
      Just d -> push (PSReal d)
      Nothing -> error "typecheck: cvr string parse error"
    _ -> error "typecheck: cvr expected number or string"

-- 32-bit xorshift PRNG masked to [0, 2^31 - 1]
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

-- Seed the PRNG state (masked to 31-bit non-negative range).
psSrand :: Interpreter ()
psSrand = do
  seed <-
    pop >>= \case
      PSInteger n -> return (n `mod` 2147483648)
      _ -> error "typecheck: srand expected integer"
  modify (\st -> st {randSeed = seed})

psRrand :: Interpreter ()
psRrand = gets randSeed >>= push . PSInteger

psUsertime :: Interpreter ()
psUsertime = do
  t <- liftIO getCPUTime
  push (PSInteger (fromIntegral (t `div` 1000000000)))