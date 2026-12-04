-- Core PostScript data types, graphics state, and interpreter monad definition.
module PostScript.Types where

import Control.Monad.State.Strict (StateT)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

-- Core PostScript Data Object
data Object
  = PSInteger !Int
  | PSReal !Double
  | PSBoolean !Bool
  | PSString !String
  | PSName !String
  | PSSymbol !String
  | PSOperator !String
  | PSBlock ![Object]
  | PSDict !Int
  | PSArray !Int
  | PSNull
  | PSMark
  | PSSave !Int
  deriving (Show, Eq)

-- 2D Affine Transformation Matrix
type Matrix = (Double, Double, Double, Double, Double, Double)

identityMatrix :: Matrix
identityMatrix = (1.0, 0.0, 0.0, 1.0, 0.0, 0.0)

-- Vector path segments
data PathSegment
  = MoveTo !Double !Double
  | LineTo !Double !Double
  | CurveTo !Double !Double !Double !Double !Double !Double
  | Arc !Double !Double !Double !Double !Double
  | ArcN !Double !Double !Double !Double !Double
  | ClosePath
  deriving (Show, Eq)

-- Drawing and visual styling state
data GraphicsState = GraphicsState
  { ctm :: !Matrix,
    currentPath :: ![PathSegment],
    currentPoint :: !(Maybe (Double, Double)),
    rgbColor :: !(Double, Double, Double),
    lineWidth :: !Double,
    lineCap :: !Int,
    lineJoin :: !Int,
    miterLimit :: !Double,
    dashArray :: ![Double],
    dashOffset :: !Double,
    fontName :: !String,
    fontSize :: !Double,
    clipPath :: !(Maybe [PathSegment])
  }
  deriving (Show, Eq)

-- Default initial system dictionary containing standard constants
defaultSystemDict :: Map String Object
defaultSystemDict =
  Map.fromList
    [ ("true", PSBoolean True),
      ("false", PSBoolean False)
    ]

-- Intermediate representation for graphic painting actions
data GraphicCommand
  = DrawStroke GraphicsState [PathSegment]
  | DrawFill GraphicsState Bool [PathSegment]
  | DrawText GraphicsState (Double, Double) String
  | DrawPage
  deriving (Show, Eq)

-- Top-level global interpreter execution state
data PSState = PSState
  { operandStack :: ![Object],
    dictStack :: ![Int],
    dictHeap :: !(Map Int (Map String Object)),
    arrayHeap :: !(Map Int [Object]),
    nextId :: !Int,
    randSeed :: !Int,
    gState :: !GraphicsState,
    gStateStack :: ![GraphicsState],
    saveSnapshots :: ![(Int, Map Int (Map String Object), Map Int [Object], GraphicsState)],
    canvasElements :: ![String],
    graphicCommands :: ![GraphicCommand],
    executionTerminated :: !Bool,
    loopExited :: !Bool,
    printAction :: String -> IO ()
  }

instance Show PSState where
  show s =
    "PSState { operandStack = "
      ++ show (operandStack s)
      ++ ", executionTerminated = "
      ++ show (executionTerminated s)
      ++ " }"

-- Interpreter monad stack
type Interpreter a = StateT PSState IO a

-- Default initial graphics state
initGraphicsState :: GraphicsState
initGraphicsState =
  GraphicsState
    { ctm = identityMatrix,
      currentPath = [],
      currentPoint = Nothing,
      rgbColor = (0.0, 0.0, 0.0),
      lineWidth = 1.0,
      lineCap = 0,
      lineJoin = 0,
      miterLimit = 10.0,
      dashArray = [],
      dashOffset = 0.0,
      fontName = "Helvetica",
      fontSize = 10.0,
      clipPath = Nothing
    }

-- Default initial interpreter state
initPSState :: PSState
initPSState =
  PSState
    { operandStack = [],
      dictStack = [0, 0, 0],
      dictHeap = Map.singleton 0 defaultSystemDict,
      arrayHeap = Map.empty,
      nextId = 1,
      randSeed = 1,
      gState = initGraphicsState,
      gStateStack = [],
      saveSnapshots = [],
      canvasElements = [],
      graphicCommands = [],
      executionTerminated = False,
      loopExited = False,
      printAction = putStr
    }
