module Analysis (Analysis (..), analyse, externalCommands, dynamicCallCount, parse) where

import Data.Bifunctor (bimap)
import Language.Bash.Parse (parse)
import Language.Bash.Syntax
import Language.Bash.Word (Span (..), Word)
import Prelude hiding (Word)

import qualified Data.Set as Set

{-
  # TODO

  * Print the dynamic commands using `pretty`
  * Include commands from `exec`
  * Add a golden test using `test.sh`
-}

-- ---------------------------------------------------------------------------
-- Word helpers
-- ---------------------------------------------------------------------------

-- | Try to extract a plain literal string from a 'Word'.
-- Returns 'Nothing' if the word contains any dynamic span (parameter
-- expansion, command substitution, arithmetic, etc.), because we cannot
-- statically determine what command it resolves to.
literalWord :: Word -> Maybe String
literalWord = traverse spanChar
  where
    spanChar (Char c)   = Just c
    spanChar (Escape c) = Just c
    spanChar _          = Nothing   -- dynamic: $var, `cmd`, $(…), ${…}, …

-- ---------------------------------------------------------------------------
-- Builtin / keyword sets
-- ---------------------------------------------------------------------------

-- | Bash special built-ins (POSIX) plus common built-ins and keywords that do
-- not correspond to external binaries.  Extend as needed for your scripts.
builtins :: Set.Set String
builtins = Set.fromList
  [ -- POSIX special built-ins
    ".", ":", "[", "break", "continue", "eval", "exec", "exit", "export"
  , "readonly", "return", "set", "shift", "times", "trap", "unset"
    -- Common bash built-ins
  , "alias", "bind", "builtin", "caller", "cd", "command", "compgen"
  , "complete", "compopt", "declare", "dirs", "disown", "echo", "enable"
  , "false", "fc", "fg", "getopts", "hash", "help", "history", "jobs"
  , "kill", "let", "local", "logout", "mapfile", "popd", "printf", "pushd"
  , "pwd", "read", "readarray", "source", "suspend", "test", "true", "type"
  , "typeset", "ulimit", "umask", "unalias", "wait"
    -- Bash keywords (compound-command openers etc.)
  , "if", "then", "else", "elif", "fi", "case", "esac", "for", "while"
  , "until", "do", "done", "in", "function", "select", "time", "coproc"
  , "{", "}", "[[", "]]", "!"
  ]

-- | Commands that are implemented by bash itself even though they look like
-- external calls in simple analysis.
isBuiltin :: String -> Bool
isBuiltin cmd = Set.member cmd builtins

-- ---------------------------------------------------------------------------
-- AST traversal
-- ---------------------------------------------------------------------------

-- | Collected analysis results for a single script file.
data Analysis = Analysis
  { definedFunctions :: Set.Set String   -- ^ functions defined in this file
  , calledCommands   :: [(String, Bool)] -- ^ (name, isLiteral) pairs in call order
  }

instance Semigroup Analysis where
  a <> b = Analysis
    { definedFunctions = definedFunctions a <> definedFunctions b
    , calledCommands   = calledCommands   a <> calledCommands   b
    }

instance Monoid Analysis where
  mempty = Analysis Set.empty []

-- | Analyse a parsed 'List' (top-level script body).
analyseList :: List -> Analysis
analyseList (List stmts) = foldMap analyseStatement stmts

analyseStatement :: Statement -> Analysis
analyseStatement (Statement andOr _) = analyseAndOr andOr

analyseAndOr :: AndOr -> Analysis
analyseAndOr (Last pipeline)    = analysePipeline pipeline
analyseAndOr (And  pipeline ao) = analysePipeline pipeline <> analyseAndOr ao
analyseAndOr (Or   pipeline ao) = analysePipeline pipeline <> analyseAndOr ao

analysePipeline :: Pipeline -> Analysis
analysePipeline pipeline = foldMap analyseCommand (commands pipeline)

analyseCommand :: Command -> Analysis
analyseCommand (Command shellCmd _redirs) = analyseShellCommand shellCmd

analyseShellCommand :: ShellCommand -> Analysis

-- Record a function definition; also recurse into its body so that calls
-- *inside* the function body are captured too.
analyseShellCommand (FunctionDef name body) =
  let bodyAnalysis = analyseList body
  in  bodyAnalysis { definedFunctions = Set.insert name (definedFunctions bodyAnalysis) }

-- The head word of a SimpleCommand is the command name.
-- Prepend assignments ([Assign]) are variable assignments, not commands.
analyseShellCommand (SimpleCommand assigns []) = foldMap analyseAssign assigns
analyseShellCommand (SimpleCommand assigns (headWord : args)) =
  mconcat
    [ case literalWord headWord of
        Just name -> mempty { calledCommands = [(name, True)] }
        Nothing   -> mempty { calledCommands = [("<dynamic>", False)] }
    , foldMap analyseAssign assigns
    , foldMap analyseWord args
    ]

-- AssignBuiltin: declare/export/local/typeset/etc.  The head is the builtin
-- itself; treat it like a SimpleCommand head.
analyseShellCommand (AssignBuiltin w args) =
  mconcat
    [ case literalWord w of
        Just name -> mempty { calledCommands = [(name, True)] }
        Nothing   -> mempty { calledCommands = [("<dynamic>", False)] }
    , foldMap (either analyseAssign mempty) args
    ]

-- Compound commands — recurse into nested lists.
analyseShellCommand (Subshell list)          = analyseList list
analyseShellCommand (Group   list)           = analyseList list
analyseShellCommand (If cond thenL elseL)    =
  analyseList cond <> analyseList thenL <> foldMap analyseList elseL
analyseShellCommand (While cond body)        = analyseList cond <> analyseList body
analyseShellCommand (Until cond body)        = analyseList cond <> analyseList body
analyseShellCommand (For _ _ body)           = analyseList body   -- String WordList List
analyseShellCommand (ArithFor _ body)        = analyseList body
analyseShellCommand (Select _ _ body)        = analyseList body   -- String WordList List
analyseShellCommand (Case _ clauses)         = foldMap analyseClause clauses
analyseShellCommand (Coproc _ cmd)           = analyseCommand cmd
analyseShellCommand (Arith _)                = mempty
analyseShellCommand (Cond _)                 = mempty             -- CondExpr Word

analyseAssign :: Assign -> Analysis
analyseAssign (Assign _param _op (RValue w)) = analyseWord w
analyseAssign (Assign _param _op (RArray ws)) = foldMap (analyseWord . snd) ws

analyseWord :: Word -> Analysis
analyseWord = foldMap analyseSpan

analyseSpan :: Span -> Analysis
analyseSpan (Single w) = analyseWord w
analyseSpan (Double w) = analyseWord w
analyseSpan (ANSIC w) = analyseWord w
analyseSpan (Locale w) = analyseWord w
analyseSpan (Backquote w) = analyseWord w
analyseSpan (CommandSubst s) = either error id $ analyse "CommandSubst" s
analyseSpan (ProcessSubst _op s) = either error id $ analyse "ProcessSubst" s
analyseSpan _ = mempty

analyseClause :: CaseClause -> Analysis
analyseClause (CaseClause _patterns body _term) = analyseList body

-- ---------------------------------------------------------------------------
-- Reporting
-- ---------------------------------------------------------------------------

-- | Parse and analyse a script
analyse :: FilePath -> String -> Either String Analysis
analyse path = bimap show analyseList . parse path

-- | Given an 'Analysis', return the set of external command names that are:
--   * not a bash builtin / keyword
--   * not a function defined within the same analysis scope
--   * a literal string (dynamic calls are reported separately)
externalCommands :: Analysis -> Set.Set String
externalCommands a =
  Set.fromList
    [ cmd
    | (cmd, True) <- calledCommands a
    , not (isBuiltin cmd)
    , not (Set.member cmd (definedFunctions a))
    ]

dynamicCallCount :: Analysis -> Int
dynamicCallCount a = length [() | (_, False) <- calledCommands a]
