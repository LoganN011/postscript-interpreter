-- Stack, dictionary heap, array heap, and loop helpers for the interpreter.
module PostScript.Environment
  ( push,
    pop,
    peek,
    popTwo,
    toDouble,
    popNum,
    lookupDict,
    defineSymbol,
    pushDict,
    popDict,
    newArray,
    newDict,
    modifyGState,
    toCode,
    runLoopStep,
    loopWhile,
    isBuiltin,
  )
where

import Control.Monad.State.Strict (get, gets, modify, state)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import PostScript.Types

-- Push an Object onto the top of operandStack (LIFO)
push :: Object -> Interpreter ()
push obj = modify (\s -> s {operandStack = obj : operandStack s})

-- Pop the top Object off operandStack (errors on stack underflow)
pop :: Interpreter Object
pop = state $ \s -> case operandStack s of
  (x : xs) -> (x, s {operandStack = xs})
  [] -> error "stack empty"

-- Inspect the top Object on operandStack without removing it
peek :: Interpreter Object
peek = gets $ \s -> case operandStack s of
  (x : _) -> x
  [] -> error "stack empty on peek"

-- Pop top two items from operandStack: returns (top, second)
popTwo :: Interpreter (Object, Object)
popTwo = state $ \s -> case operandStack s of
  (x : y : xs) -> ((x, y), s {operandStack = xs})
  _ -> error "stack empty on popTwo"

-- Extract numeric value as Double
toDouble :: Object -> Maybe Double
toDouble (PSInteger n) = Just (fromIntegral n)
toDouble (PSReal r) = Just r
toDouble _ = Nothing

-- Pop a numeric value from operandStack as Double
popNum :: Interpreter Double
popNum =
  pop >>= \case
    PSInteger n -> pure (fromIntegral n)
    PSReal r -> pure r
    other -> error ("typecheck: expected number, got " ++ show other)

-- Dynamic scoping: search dictStack top-to-bottom for a key
lookupDict :: String -> Interpreter (Maybe Object)
lookupDict key = gets $ \s ->
  let heap = dictHeap s
      go [] = Nothing
      go (did : rest) = case Map.lookup did heap >>= Map.lookup key of
        Just val -> Just val
        Nothing -> go rest
   in go (dictStack s)

-- Bind a key-value pair in currentdict (top of dictStack, per PostScript 'def' rule)
defineSymbol :: String -> Object -> Interpreter ()
defineSymbol key val = modify $ \s -> case dictStack s of
  [] -> error "no active dictionary"
  (did : _) -> s {dictHeap = Map.adjust (Map.insert key val) did (dictHeap s)}

-- Push a dictionary ID onto dictStack (used by 'begin')
pushDict :: Int -> Interpreter ()
pushDict did = modify (\s -> s {dictStack = did : dictStack s})

-- Pop the top dictionary off dictStack (cannot pop the root systemdict)
popDict :: Interpreter Int
popDict = do
  dids <- gets dictStack
  case dids of
    (did : ds@(_ : _)) -> modify (\s -> s {dictStack = ds}) >> return did
    _ -> error "Cannot pop root dictionary"

-- Allocate a mutable array on arrayHeap and return its PSArray ID reference
newArray :: [Object] -> Interpreter Object
newArray xs = do
  aid <- gets nextId
  modify (\s -> s {arrayHeap = Map.insert aid xs (arrayHeap s), nextId = aid + 1})
  return (PSArray aid)

-- Allocate a mutable dictionary on dictHeap and return its PSDict ID reference
newDict :: Map String Object -> Interpreter Object
newDict d = do
  did <- gets nextId
  modify (\s -> s {dictHeap = Map.insert did d (dictHeap s), nextId = did + 1})
  return (PSDict did)

-- Change the active GraphicsState
modifyGState :: (GraphicsState -> GraphicsState) -> Interpreter ()
modifyGState f = modify (\s -> s {gState = f (gState s)})

-- Extract executable code objects from a block or single object
toCode :: Object -> [Object]
toCode (PSBlock objs) = objs
toCode obj = [obj]

-- | Step an action within a loop body, stopping early on exit or termination
runLoopStep :: Interpreter () -> Interpreter () -> Interpreter ()
runLoopStep action onContinue = do
  action
  st <- get
  if loopExited st
    then modify (\s -> s {loopExited = False})
    else
      if executionTerminated st
        then return ()
        else onContinue

-- Execute a sequence of loop iterations, stopping early on quit or exit
loopWhile :: [Interpreter ()] -> Interpreter ()
loopWhile [] = return ()
loopWhile (action : rest) = do
  s <- get
  if executionTerminated s || loopExited s
    then return ()
    else runLoopStep action (loopWhile rest)

-- Built-in operator name set for O(log n) lookup
builtinSet :: Set String
builtinSet =
  Set.fromList $
    words
      "pop dup exch index roll copy clear count pstack stack array length get put forall aload astore [ ] << >> mark counttomark cleartomark = == print quit \
      \add sub mul div idiv mod neg abs ceiling floor round truncate sqrt atan cos sin exp ln log cvi cvr rand srand rrand bitshift usertime \
      \def dict begin end known load where cleardictstack userdict systemdict currentdict countdictstack dictstack maxlength undef store eq ne gt ge lt le and or not xor if ifelse repeat for exec loop exit bind cvx cvlit cvn xcheck type string cvs cvrs anchorsearch search token \
      \matrix initmatrix defaultmatrix identmatrix currentmatrix setmatrix translate scale rotate concat concatmatrix invertmatrix transform itransform dtransform idtransform \
      \newpath moveto rmoveto lineto rlineto curveto rcurveto arc arcn arcto closepath currentpoint pathbbox flattenpath pathforall clippath strokepath \
      \findfont scalefont setfont currentfont show ashow widthshow awidthshow kshow stringwidth charpath makefont definefont \
      \gsave grestore grestoreall save restore setrgbcolor setgray setcmykcolor sethsbcolor currentrgbcolor currentgray currentlinewidth currentmiterlimit setlinewidth setlinecap setlinejoin setmiterlimit setdash stroke fill eofill clip eoclip initclip showpage"

-- Check whether a symbol name is a recognized built-in operator
isBuiltin :: String -> Bool
isBuiltin s = Set.member s builtinSet
