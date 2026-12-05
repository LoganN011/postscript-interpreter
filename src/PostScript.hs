-- Top-level library entry point re-exporting types, lexer, and evaluator.
module PostScript
  ( module PostScript.Types,
    module PostScript.Lexer,
    module PostScript.Evaluator,
    executeScript,
    executeScriptWith,
  )
where

import PostScript.Evaluator
import PostScript.Lexer
import PostScript.Types

-- Run a PostScript source string from the default initial state.
executeScript :: String -> IO (Either String PSState)
executeScript = executeScriptWith initPSState

-- Run a PostScript source string from a custom initial state.
executeScriptWith :: PSState -> String -> IO (Either String PSState)
executeScriptWith s0 input = case parsePostScript input of
  Left err -> return (Left ("Parse error: " ++ err))
  Right objs -> runInterpreter objs s0