-- Top-level PostScript library entry point re-exporting types, lexer, and evaluator.
module PostScript
  ( -- Top-level PostScript library entry point re-exporting types, lexer, and evaluator.
module PostScript.Types,
    -- Top-level PostScript library entry point re-exporting types, lexer, and evaluator.
module PostScript.Lexer,
    -- Top-level PostScript library entry point re-exporting types, lexer, and evaluator.
module PostScript.Evaluator,
    executeScript,
  )
where

import PostScript.Evaluator
import PostScript.Lexer
import PostScript.Types

-- Executes a raw PostScript source string from a default initial interpreter state
executeScript :: String -> IO (Either String PSState)
executeScript = executeScriptWith initPSState

-- Executes a raw PostScript source string starting from a provided initial 'PSState'.
executeScriptWith :: PSState -> String -> IO (Either String PSState)
executeScriptWith s0 input = case parsePostScript input of
  Left err -> return (Left ("Parse error: " ++ err))
  Right objs -> runInterpreter objs s0