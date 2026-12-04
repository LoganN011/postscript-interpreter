-- Main PostScript evaluator and built-in operator dispatch table.
module PostScript.Evaluator
  ( evalProgram,
    evalObject,
    executeBuiltin,
    runInterpreter,
  )
where

import Control.Exception (SomeException, displayException, try)
import Control.Monad (unless)
import Control.Monad.State.Strict (execStateT, get)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import PostScript.Environment (lookupDict, pop, push)
import PostScript.Lexer (parseOneToken)
import PostScript.Primitives.Control
  ( psAnd,
    psBind,
    psBitshift,
    psEq,
    psExec,
    psExit,
    psFor,
    psGe,
    psGt,
    psIf,
    psIfelse,
    psLe,
    psLoop,
    psLt,
    psNe,
    psNot,
    psOr,
    psRepeat,
    psXor,
  )
import PostScript.Primitives.Dictionary
  ( psBegin,
    psCleardictstack,
    psCountdictstack,
    psCurrentdict,
    psDef,
    psDict,
    psDictstack,
    psEnd,
    psKnown,
    psLoad,
    psMaxlength,
    psStore,
    psSystemdict,
    psUndef,
    psUserdict,
    psWhere,
  )
import PostScript.Primitives.Graphics.Path
  ( psArc,
    psArcn,
    psArcto,
    psClippath,
    psClosepath,
    psCurrentpoint,
    psCurveto,
    psFlattenpath,
    psLineto,
    psMoveto,
    psNewpath,
    psPathbbox,
    psPathforall,
    psRcurveto,
    psRlineto,
    psRmoveto,
    psStrokepath,
  )
import PostScript.Primitives.Graphics.State
  ( psClip,
    psCurrentgray,
    psCurrentlinewidth,
    psCurrentmiterlimit,
    psCurrentrgbcolor,
    psEoclip,
    psEofill,
    psFill,
    psGrestore,
    psGrestoreall,
    psGsave,
    psInitclip,
    psRestore,
    psSave,
    psSetcmykcolor,
    psSetdash,
    psSetgray,
    psSethsbcolor,
    psSetlinecap,
    psSetlinejoin,
    psSetlinewidth,
    psSetmiterlimit,
    psSetrgbcolor,
    psShowpage,
    psStroke,
  )
import PostScript.Primitives.Graphics.Text
  ( psAshow,
    psAwidthshow,
    psCharpath,
    psCurrentfont,
    psDefinefont,
    psFindfont,
    psKshow,
    psMakefont,
    psScalefont,
    psSetfont,
    psShow,
    psStringwidth,
    psWidthshow,
  )
import PostScript.Primitives.Graphics.Transform
  ( psConcat,
    psConcatmatrix,
    psCurrentmatrix,
    psDefaultmatrix,
    psDtransform,
    psIdentmatrix,
    psIdtransform,
    psInitmatrix,
    psInvertmatrix,
    psItransform,
    psMatrix,
    psRotate,
    psScale,
    psSetmatrix,
    psTransform,
    psTranslate,
  )
import PostScript.Primitives.Math
  ( psAbs,
    psAdd,
    psAtan,
    psCeiling,
    psCos,
    psCvi,
    psCvr,
    psDiv,
    psExp,
    psFloor,
    psIdiv,
    psLn,
    psLog,
    psMod,
    psMul,
    psNeg,
    psRand,
    psRound,
    psRrand,
    psSin,
    psSqrt,
    psSrand,
    psSub,
    psTruncate,
    psUsertime,
  )
import PostScript.Primitives.Stack
  ( psAload,
    psAnchorsearch,
    psArray,
    psAstore,
    psClear,
    psClearToMark,
    psCopy,
    psCount,
    psCountToMark,
    psCvlit,
    psCvn,
    psCvrs,
    psCvs,
    psCvx,
    psDup,
    psEndArray,
    psEndDict,
    psExch,
    psForall,
    psGet,
    psIndex,
    psLength,
    psMark,
    psPop,
    psPrint,
    psPrintDebug,
    psPrintEq,
    psPstack,
    psPut,
    psQuit,
    psRoll,
    psSearch,
    psStack,
    psStartDict,
    psStringAlloc,
    psType,
    psXcheck,
  )
import PostScript.Types (Interpreter, Object (..), PSState (..))

-- Execute a token list sequentially, stopping early on 'quit' or 'exit'
evalProgram :: [Object] -> Interpreter ()
evalProgram [] = pure ()
evalProgram (x : xs) = do
  s <- get
  unless (executionTerminated s || loopExited s) $ do
    evalObject x
    evalProgram xs

-- PostScript object evaluation rules:
-- PSOperator (from //name or bind) runs builtin directly;
-- PSSymbol looks up dictStack top-to-bottom (executes blocks/ops, pushes values, or falls back to builtins);
-- all literals (numbers, strings, /names, {blocks}, dicts, arrays) push onto operandStack.
evalObject :: Object -> Interpreter ()
evalObject (PSOperator name) = executeBuiltin name
evalObject (PSSymbol name) = do
  mVal <- lookupDict name
  case mVal of
    Just (PSBlock code) -> evalProgram code
    Just (PSOperator op) -> executeBuiltin op
    Just (PSSymbol sym) -> evalObject (PSSymbol sym)
    Just val -> push val
    Nothing -> executeBuiltin name
evalObject obj = push obj

-- Builtin operator dispatch table
builtinTable :: Map String (Interpreter ())
builtinTable =
  Map.fromList
    [ -- Stack Primitives
      ("pop", psPop),
      ("dup", psDup),
      ("exch", psExch),
      ("index", psIndex),
      ("roll", psRoll),
      ("copy", psCopy),
      ("clear", psClear),
      ("count", psCount),
      ("pstack", psPstack),
      ("stack", psStack),
      -- Container & Array Primitives
      ("array", psArray),
      ("string", psStringAlloc),
      ("length", psLength),
      ("get", psGet),
      ("put", psPut),
      ("forall", psForall evalProgram),
      ("aload", psAload),
      ("astore", psAstore),
      ("cvx", psCvx),
      ("cvlit", psCvlit),
      ("cvn", psCvn),
      ("xcheck", psXcheck),
      ("type", psType),
      ("cvs", psCvs),
      ("cvrs", psCvrs),
      ("anchorsearch", psAnchorsearch),
      ("search", psSearch),
      ("token", psToken),
      ("[", psMark),
      ("]", psEndArray),
      ("<<", psStartDict),
      (">>", psEndDict),
      ("mark", psMark),
      ("counttomark", psCountToMark),
      ("cleartomark", psClearToMark),
      -- Output & Session Primitives
      ("=", psPrintEq),
      ("==", psPrintDebug),
      ("print", psPrint),
      ("quit", psQuit),
      -- Math Primitives
      ("add", psAdd),
      ("sub", psSub),
      ("mul", psMul),
      ("div", psDiv),
      ("idiv", psIdiv),
      ("mod", psMod),
      ("neg", psNeg),
      ("abs", psAbs),
      ("ceiling", psCeiling),
      ("floor", psFloor),
      ("round", psRound),
      ("truncate", psTruncate),
      ("cvi", psCvi),
      ("cvr", psCvr),
      ("rand", psRand),
      ("srand", psSrand),
      ("rrand", psRrand),
      ("bitshift", psBitshift),
      ("usertime", psUsertime),
      ("sqrt", psSqrt),
      ("atan", psAtan),
      ("cos", psCos),
      ("sin", psSin),
      ("exp", psExp),
      ("ln", psLn),
      ("log", psLog),
      -- Dictionary Primitives
      ("def", psDef),
      ("dict", psDict),
      ("begin", psBegin),
      ("end", psEnd),
      ("known", psKnown),
      ("load", psLoad),
      ("where", psWhere),
      ("cleardictstack", psCleardictstack),
      ("userdict", psUserdict),
      ("systemdict", psSystemdict),
      ("currentdict", psCurrentdict),
      ("countdictstack", psCountdictstack),
      ("dictstack", psDictstack),
      ("maxlength", psMaxlength),
      ("undef", psUndef),
      ("store", psStore),
      -- Relational & Boolean Primitives
      ("eq", psEq),
      ("ne", psNe),
      ("gt", psGt),
      ("ge", psGe),
      ("lt", psLt),
      ("le", psLe),
      ("and", psAnd),
      ("or", psOr),
      ("not", psNot),
      ("xor", psXor),
      -- Control Flow Primitives (passing `evalProgram` for recursive execution)
      ("if", psIf evalProgram),
      ("ifelse", psIfelse evalProgram),
      ("repeat", psRepeat evalProgram),
      ("for", psFor evalProgram),
      ("exec", psExec evalProgram),
      ("loop", psLoop evalProgram),
      ("exit", psExit),
      ("bind", psBind),
      -- Graphics 2D Matrix & Transformation Primitives
      ("matrix", psMatrix),
      ("initmatrix", psInitmatrix),
      ("defaultmatrix", psDefaultmatrix),
      ("identmatrix", psIdentmatrix),
      ("currentmatrix", psCurrentmatrix),
      ("setmatrix", psSetmatrix),
      ("translate", psTranslate),
      ("scale", psScale),
      ("rotate", psRotate),
      ("concat", psConcat),
      ("concatmatrix", psConcatmatrix),
      ("invertmatrix", psInvertmatrix),
      ("transform", psTransform),
      ("itransform", psItransform),
      ("dtransform", psDtransform),
      ("idtransform", psIdtransform),
      -- Graphics Path Construction & Geometry Primitives
      ("newpath", psNewpath),
      ("moveto", psMoveto),
      ("rmoveto", psRmoveto),
      ("lineto", psLineto),
      ("rlineto", psRlineto),
      ("curveto", psCurveto),
      ("rcurveto", psRcurveto),
      ("arc", psArc),
      ("arcn", psArcn),
      ("arcto", psArcto),
      ("closepath", psClosepath),
      ("currentpoint", psCurrentpoint),
      ("pathbbox", psPathbbox),
      ("flattenpath", psFlattenpath),
      ("pathforall", psPathforall evalProgram),
      ("clippath", psClippath),
      -- Graphics State, Color & Painting Primitives
      ("gsave", psGsave),
      ("grestore", psGrestore),
      ("grestoreall", psGrestoreall),
      ("save", psSave),
      ("restore", psRestore),
      ("setrgbcolor", psSetrgbcolor),
      ("setgray", psSetgray),
      ("setcmykcolor", psSetcmykcolor),
      ("sethsbcolor", psSethsbcolor),
      ("currentrgbcolor", psCurrentrgbcolor),
      ("currentgray", psCurrentgray),
      ("currentlinewidth", psCurrentlinewidth),
      ("setlinewidth", psSetlinewidth),
      ("setlinecap", psSetlinecap),
      ("setlinejoin", psSetlinejoin),
      ("setmiterlimit", psSetmiterlimit),
      ("currentmiterlimit", psCurrentmiterlimit),
      ("setdash", psSetdash),
      ("stroke", psStroke),
      ("fill", psFill),
      ("eofill", psEofill),
      ("clip", psClip),
      ("eoclip", psEoclip),
      ("initclip", psInitclip),
      ("strokepath", psStrokepath),
      ("showpage", psShowpage),
      -- Font & Text Primitives
      ("findfont", psFindfont),
      ("scalefont", psScalefont),
      ("setfont", psSetfont),
      ("currentfont", psCurrentfont),
      ("show", psShow),
      ("ashow", psAshow),
      ("widthshow", psWidthshow),
      ("awidthshow", psAwidthshow),
      ("kshow", psKshow evalProgram),
      ("stringwidth", psStringwidth),
      ("charpath", psCharpath),
      ("makefont", psMakefont),
      ("definefont", psDefinefont)
    ]

-- Builtin operator dispatcher
executeBuiltin :: String -> Interpreter ()
executeBuiltin name =
  case Map.lookup name builtinTable of
    Just action -> action
    Nothing -> error ("Undefined symbol: " ++ name)

-- 'token': string token -> post token true OR false
psToken :: Interpreter ()
psToken = do
  pop >>= \case
    PSString s -> case parseOneToken s of
      Just (obj, rest) -> do
        push (PSString rest)
        push obj
        push (PSBoolean True)
      Nothing -> push (PSBoolean False)
    _ -> error "token requires string"

-- Top-level runner that executes an object stream from an initial state
runInterpreter :: [Object] -> PSState -> IO (Either String PSState)
runInterpreter objs s0 =
  either (Left . displayException) Right
    <$> (try (execStateT (evalProgram objs) s0) :: IO (Either SomeException PSState))