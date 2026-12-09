module CommandLine ( Command(..)
                   , Options(..), Backend(..)
                   , getOptions
                   , options
                   , throwOptError
                   , OptsHS(..)
                   ) where

import Data.Text(Text)
import qualified Data.Text as Text
import Data.List(intercalate)
import Data.String(fromString)
import Data.Map(Map)
import qualified Data.Map as Map
import Control.Exception(throwIO)
import System.Environment(getArgs)
import System.FilePath(takeExtension)
import System.Exit(exitSuccess)
import SimpleGetOpt

data Command =
    DumpRaw
  | DumpResolve
  | DumpTC
  | DumpTypes
  | DumpSpec
  | DumpCore
  | DumpVM
  | DumpGraph Bool
  | DumpGen
  | CompileHS
  | CompileCPP
  | CompileRust
  | Interp (Maybe FilePath)
  | JStoHTML
  | ShowHelp
  | SaveRtsRust
    deriving Show

data Backend = UseInterp | UseCore | UseVM | UsePGen Bool
    deriving Show

data Options =
  Options { optCommand   :: Command
          , optParserDDL :: Maybe FilePath
          , optShowTypesExtern :: Bool
          , optShowTypesDecl :: Maybe Text
          , optShowTypesModule :: Maybe Text
          , optEntries   :: [String]
          , optBackend   :: Backend
          , optForceUTF8 :: Bool
          , optShowJS    :: Bool
          , optShowHTML  :: Bool
          , optTracedValues :: Bool
          , optInline    :: Bool
          , optInlineThis :: [String]
          , optStripFail :: Bool
          , optNoLoops :: Bool
          , optNoBitdata :: Bool
          , optSpecTys   :: Bool
          , optDeterminize :: Bool
          , optNoMatch :: Bool
          , optShrinkBiased :: Bool
          , optInlineCaseCase :: Bool
          , optCheckCore  :: Bool
          , optOutDir    :: Maybe FilePath
          , optRustOutputFile :: Maybe FilePath
          , optOutDirHeaders :: Maybe FilePath
          , optHS        :: OptsHS
          , optNoWarnUnbiasedFront :: Bool
          , optNoWarnUnbiased :: Bool
          , optErrorStacks :: Bool
          , optUserState :: Maybe String
          , optExtraInclude :: [String]
          , optExtraImport :: [String]
          , optUserFun :: Maybe String
          , optFileRoot :: String
          , optVM_do_mm :: Bool -- ^ Should we do memomry management in VM
          , optUserNS :: String
          , optSaveGluefactory :: Bool  -- ^ Should we generate the gluefactory files
          , optSaveRTS :: Bool  -- ^ Should we generate the RTS files
          , optExternMods :: Map Text String
            -- ^ maps an external module to its backend-specific qualifier
          , optUseLazyStream :: Bool
          , optMaxSpecializations :: Int

          , optModulePath :: [String]
            -- ^ Search for modules in these paths

          , optDetailedErrors :: Maybe FilePath
            -- ^ Should we produce very detailed error messages
            -- We could break that up into more options.
            -- 'Nothing' means no detailed errors, `Just` contains
            -- the directory where we should save stuff

          , optCBindings :: Bool  -- ^ Should we generate a native Rust library or C-compatible shared/static libraries
          
          , optRTSPath :: Maybe FilePath
            -- ^ Path to the RTS (runtime system)
          , optGluefactoryPath :: Maybe FilePath
            -- ^ Path to the gluefactory (C compatability layer)

          , optParams :: [String]
          } deriving Show

defaultOptions :: Options
defaultOptions =
  Options { optCommand   = DumpTC
          , optParserDDL = Nothing
          , optShowTypesExtern = False
          , optShowTypesDecl = Nothing
          , optShowTypesModule = Nothing
          , optBackend   = UseInterp
          , optEntries   = []
          , optForceUTF8 = True
          , optShowJS    = False
          , optShowHTML  = False
          , optTracedValues = False
          , optInline    = False
          , optInlineThis = []
          , optStripFail = False
          , optNoLoops = True
          , optNoBitdata = False
          , optSpecTys   = False
          , optCheckCore = True
          , optDeterminize = False
          , optNoMatch = True
          , optShrinkBiased = True
          , optInlineCaseCase = True
          , optOutDir    = Nothing
          , optRustOutputFile = Nothing
          , optOutDirHeaders    = Nothing
          , optNoWarnUnbiasedFront = False
          , optNoWarnUnbiased = False
          , optHS        = noOptsHS
          , optParams    = []
          , optErrorStacks = True
          , optUserState = Nothing
          , optExtraInclude = []
          , optExtraImport = []
          , optUserFun = Nothing
          , optFileRoot = "main_parser"
          , optUserNS = defaultUserSpace
          , optExternMods = Map.empty
          , optModulePath = []
          , optDetailedErrors = Nothing
          , optRTSPath = Nothing
          , optCBindings = False
          , optGluefactoryPath = Nothing
          , optUseLazyStream = False
          , optMaxSpecializations = 20
          , optVM_do_mm = True
          , optSaveGluefactory = False
          , optSaveRTS = False
          }

defaultUserSpace :: String
defaultUserSpace = "User"


--------------------------------------------------------------------------------
data OptsHS =
  OptsHS
    { hsoptMonad   :: Maybe String
    , hsoptImports :: [ (String,Maybe String) ]   -- module as A
    , hsoptPrims   :: [ (Text,Text,String) ]  -- (mod,prim,haskellVar)
    , hsoptFile    :: Maybe FilePath
    , hsoptVM      :: Bool
    } deriving Show

noOptsHS :: OptsHS
noOptsHS =
  OptsHS
    { hsoptMonad   = Nothing
    , hsoptImports = []
    , hsoptPrims   = []
    , hsoptFile    = Nothing
    , hsoptVM      = True
    }

noOptHS :: (OptsHS -> Either String OptsHS) ->
           Options -> Either String Options
noOptHS f o =
  do o1 <- f (optHS o)
     pure o { optHS = o1 }

reqOptHS :: (String -> OptsHS -> Either String OptsHS) ->
            String -> Options -> Either String Options
reqOptHS f s o =
  do o1 <- f s (optHS o)
     pure o { optHS = o1 }
--------------------------------------------------------------------------------



--------------------------------------------------------------------------------
type CommandSpec = (Options -> Options, OptSpec Options)

commands :: [(String,CommandSpec)]
commands =
  [ ("run",           cmdRunOptions)
  , ("show-types",    cmdShowTypesOptions)
  , ("compile-hs",    cmdCompileHSOptions)
  , ("compile-c++",   cmdCompileCPPOptions)
  , ("compile-rust",  cmdCompileRustOptions)
  , ("json-to-html",  cmdJsonToHtmlOptions)
  , ("dump",          cmdDumpOptions)
  , ("save-rts-rust", cmdSaveRtsRustOptions)
  ]

options :: OptSpec Options
options = OptSpec
  { progArgOrder = RequireOrder
  , progDescription =
    [ "The DaeDaLus specification processor."
    , "To see command specific flags pass `--help` to the command."
    ]
  , progOptions =
      [ Option [] ["no-utf8"]
        "Use the locale settings instead of UTF8 for output."
       $ NoArg \o -> Right o { optForceUTF8 = False }

      , Option [] ["no-warn-unbiased"]
        "Do not warn about uses of unbiased choice."
        $ NoArg \s -> Right s { optNoWarnUnbiased = True }

      , Option [] ["path"]
        "Add this to the search path for modules."
        $ ReqArg "DIR" \s o -> Right o { optModulePath = s : optModulePath o }

      , helpOption
      ]

  , progParamDocs = [ (r, intercalate "\n" (progDescription h))
                    | (r,(_,h)) <- commands ]

  , progParams = \s o -> Right o { optParams = s : optParams o }
  }




cmdShowTypesOptions :: CommandSpec
cmdShowTypesOptions = (\o -> o { optCommand = DumpTypes }, opts)
  where
  opts = optWithDDL
          { progDescription = [ "Show the types of the definitions in a file." ]
          , progOptions =
              [ Option [] ["externals"]
                "Show only external declarations."
                $ NoArg \o -> Right o { optShowTypesExtern = True }

              , Option [] ["name"]
                "Show only the declaration with this name."
                $ ReqArg "NAME"
                \s o -> Right o { optShowTypesDecl = Just (Text.pack s) }

              , Option [] ["module"]
                "Show only declarations from this module."
                $ ReqArg "MODULE"
                \s o -> Right o { optShowTypesModule = Just (Text.pack s) }

              , helpOption
              ]
          }

cmdRunOptions :: CommandSpec
cmdRunOptions = (\o -> o { optCommand = Interp Nothing }, opts)
  where
  opts = optWithDDL
          { progDescription = [ "Run the interpreter." ]

          , progOptions =
              [ Option ['i'] ["input"]
                "Parse this file"
                $ ReqArg "FILE" \s o -> Right o { optCommand = Interp (Just s) }

              , Option [] ["json"]
                "Show semantics values as JSON."
                $ NoArg \o -> Right o { optShowJS = True }

              , Option [] ["traced-values"]
                "Annotate results with input file locations."
                $ NoArg \o -> Right o { optTracedValues = True }

              , Option [] ["detailed-errors"]
                "Show a lot of information in error messages"
                $ ReqArg "DIR" \d o -> Right o { optDetailedErrors = Just d }

              , Option [] ["html"]
                "Show semantics values as HTML."
                $ NoArg \o -> Right o { optShowJS = True, optShowHTML = True }

             , Option [] ["gen"]
                "Use the parser-generator interpreting"
                $ OptArg "metrics" \s o ->
                  case s of
                    Nothing -> Right o { optBackend = UsePGen False}
                    Just "metrics" -> Right o { optBackend = UsePGen True }
                    Just _ -> Left "Invalid setting for `gen`, expected `metrics`"

              , Option [] ["core"]
                "Use the Core interpreter"
                $ NoArg \o -> Right o { optBackend = UseCore }

              , Option [] ["vm"]
                "Use the VM interpreter"
                $ NoArg \o -> Right o { optBackend = UseVM }

              ] ++ coreOptions ++ vmOptions ++
              [ helpOption
              ]
          }

cmdDumpOptions :: CommandSpec
cmdDumpOptions = (\o -> o { optCommand = DumpTC }, opts)
  where
  opts = optWithDDL
           { progDescription = [ "Dump an intermediate compiler representation." ]

           , progOptions =
               [ Option [] ["parsed"]
                 "Dump parsed AST"
                 $ simpleCommand DumpRaw

               , Option [] ["resolved"]
                 "Dump name-resolved AST"
                 $ simpleCommand DumpResolve

               , Option [] ["tc"]
                 "Dump type-checked AST"
                 $ simpleCommand DumpTC

               , Option [] ["spec"]
                 "Dump specialised type-checked AST"
                 $ simpleCommand DumpSpec

               , Option [] ["core"]
                 "Dump core AST"
                $ simpleCommand DumpCore

               , Option [] ["vm"]
                 "Dump VM AST"
                $ simpleCommand DumpVM

               , Option [] ["vm-graph"]
                 "Dump VM AST"
                $ OptArg "FUN|BLOCK" \s o ->
                  Right o { optCommand = DumpGraph (s == Just "FUN") }

               , Option [] ["gen"]
                 "Dump parser-generator automaton-based parser"
                $ simpleCommand DumpGen
               ] ++
               coreOptions ++
               vmOptions ++
               [ helpOption
               ]
           }

cmdJsonToHtmlOptions :: CommandSpec
cmdJsonToHtmlOptions = (\o -> o { optCommand = JStoHTML }, opts)
  where
  opts = optSpec
          { progDescription = [ "Render externally produced JSON as HTML." ]
          , progOptions =
              [ helpOption
              ]
          , progParamDocs = [ ("FILE", "The JSON file to process.") ]
          , progParams    = \s o -> Right o { optParserDDL = Just s }
          }

cmdCompileHSOptions :: CommandSpec
cmdCompileHSOptions = (\o -> o { optCommand = CompileHS }, opts)
  where
  opts = optWithDDL
    { progDescription = [ "Generate Haskell code." ]
    , progOptions =
      [ Option [] ["out-dir"]
        "Save output in this directory."
        $ ReqArg "DIR" \s o -> Right o { optOutDir = Just s }

      , Option [] ["config"]
        "Read compiler configuraiton from this file."
        $ ReqArg "FILE"
        $ reqOptHS \s o ->
          Right o { hsoptFile = Just s }

      , Option [] ["monad"]
        "Use this parser monad (default `Parser`)."
        $ ReqArg "[QUAL.]NAME"
        $ reqOptHS \s o -> Right o { hsoptMonad = Just s }

      , Option [] ["import"]
        "Add this import to all generated Haskell modules."
        $ ReqArg "MODULE[:QUAL]"
        $ reqOptHS \s o ->
          Right o { hsoptImports = colonSplit s : hsoptImports o }

      , Option [] ["prim"]
        "Define an external Haskell primitive."
        $ ReqArg "MODULE:PRIM_NAME:EXTERNAL_NAME"
        $ reqOptHS \s o ->
          case colonSplitText s of
            (m,Just rest) | (n,Just p) <- colonSplitText rest ->
                Right o { hsoptPrims = (m, n, p) : hsoptPrims o }
            _ -> Left
              "Invalid primitve, expected: MODULE:PRIM_NAME:EXTERNAL_NAME"

      , Option [] ["vm"]
        "Use the VM backend (the default)."
        $ NoArg $ noOptHS \o -> pure o { hsoptVM = True }

      , Option [] ["old"]
        "Use the legacy Haskell backend."
        $ NoArg $ noOptHS \o -> pure o { hsoptVM = False }

      , Option [] ["no-error-stack"]
        "Disable call stack and source location tracking in errors."
        $ NoArg \o -> Right o { optErrorStacks = False }

      , helpOption
      ]
    }

cmdCompileRustOptions :: CommandSpec
cmdCompileRustOptions = (\o -> o { optCommand = CompileRust }, opts)
  where
  opts = optWithDDL
    { progDescription = [ "Generate Rust code" ]
    , progOptions =
      [ Option [] ["out-dir"]
        "Save output in this directory."
        $ ReqArg "DIR" \s o -> Right o { optOutDir = Just s }

      , Option [] ["output-file"]
        "Save only the generated Rust module in this file."
        $ ReqArg "FILE" \s o -> Right o { optRustOutputFile = Just s }

      , Option [] ["rts-path"]
        "Path to the Daedalus RTS"
        $ ReqArg "PATH" \s o -> Right o { optRTSPath = Just s }
        
      , Option [] ["save-gluefactory"]
        "Also generate the source code for the Daedalus C-to-rust gluefactory."
        $ NoArg \o -> Right o { optSaveGluefactory = True }
          
      , Option [] ["save-rts"]
        "Also generate the source code for the Daedalus RTS."
        $ NoArg \o -> Right o { optSaveRTS = True }

      , Option [] ["no-error-stack"]
        "Do not generate a grammar stack trace on error."
        $ NoArg \o -> Right o { optErrorStacks = False }

      , Option [] ["user-state"]
        "Generate a parser using this Rust type for custom user state"
        $ ReqArg "STATE_TYPE" \s o -> Right o { optUserState = Just s }

      , Option [] ["add-import"]
        "Add a Rust import to the generated parser"
        $ ReqArg "IMPORT" \s o ->
            Right o { optExtraImport = optExtraImport o ++ [s] }

      , Option [] ["user-fun"]
        "Define external functions by calling QUAL::function"
        $ ReqArg "QUAL" \s o -> Right o { optUserFun = Just s }

      , Option [] ["c-bindings"]
        "Generate static and shared libraries with C bindings, rather than a native Rust library"
        $ NoArg \o -> Right o { optCBindings = True }
        
      , Option [] ["glue-path"]
        "Path to the gluefactory crate"
        $ ReqArg "PATH" \s o -> Right o { optGluefactoryPath = Just s }

      , Option [] ["extern"]
        "Use types from MODULE under the Rust path ROOT::MODULE."
        $ ReqArg "MODULE:ROOT"
          \s o ->
            case break (== ':') s of
              (m, _ : root)
                | not (null m), not (null root) ->
                    Right o
                      { optExternMods =
                          Map.insert (Text.pack m) root
                            (optExternMods o)
                      }
              _ -> Left "`--extern` expects MODULE:ROOT"
      ] ++
      coreOptions ++
      [ helpOption
      ]
    }


cmdCompileCPPOptions :: CommandSpec
cmdCompileCPPOptions = (\o -> o { optCommand = CompileCPP }, opts)
  where
  opts = optWithDDL
    { progDescription = [ "Generate C++ code" ]
    , progOptions =
      [ Option [] ["out-dir"]
        "Save output in this directory."
        $ ReqArg "DIR" \s o -> Right o { optOutDir = Just s }

      , Option [] ["out-dir-headers"]
        "Save generated headers in this directory (defaults to `out-dir`)"
        $ ReqArg "DIR" \s o -> Right o { optOutDirHeaders = Just s }

      , Option [] ["file-root"]
        "Output file template (default: main_parser)"
        $ ReqArg "FILE" \s o -> Right o { optFileRoot = s }

      , Option [] ["user-namespace"]
        "Place type declarations in this namesapce (default: User)"
        $ ReqArg "NAMESPACE" \s o -> Right o { optUserNS = s }

      , Option [] ["no-error-stack"]
        "Do not generate a grammar stack trace on error."
        $ NoArg \o -> Right o { optErrorStacks = False }

      , Option [] ["user-state"]
        "Generate a parser using this type for custom user state"
        $ ReqArg "STATE_TYPE" \s o -> Right o { optUserState = Just s }

      , Option [] ["add-include"]
        "Add #include INCLUDE to generated files"
        $ ReqArg "INCLUDE"
          \s o -> Right o { optExtraInclude = s : optExtraInclude o }

      , Option [] ["lazy-streams"]
        "The parser can context switch to ask for more data."
        $ NoArg \o -> Right o { optUseLazyStream = True }

      , Option [] ["save-rts"]
        "Also generate the source code for the Daedalus RTS."
        $ NoArg \o -> Right o { optSaveRTS = True }

      , Option [] ["extern"]
        "Use external definitions for types from MODULE in NAMESPACE."
        $ ReqArg "MODULE[:NAMESPACE]"
          \s o -> Right o
            { optExternMods =
                let (m, namespace) =
                      case break (== ':') s of
                        (as, []) -> (as, defaultUserSpace)
                        (as, _ : bs) -> (as, bs)
                in Map.insert (Text.pack m) namespace
                     (optExternMods o)
            }
      ] ++
      coreOptions ++
      [ helpOption
      ]
    }

cmdSaveRtsRustOptions :: CommandSpec
cmdSaveRtsRustOptions = (\o -> o { optCommand = SaveRtsRust }, opts)
  where
  opts = optWithDDL
    { progDescription = [ "Save the source code for the Daedalus Rust RTS." ]
    , progOptions =
      [ helpOption
      ]
    , progParamDocs = [ ("DIR", "The directory to save the RTS (defaults to `.`).") ]
    , progParams    = \s o -> Right o { optOutDir = Just s }
    }

coreOptions :: [OptDescr Options]
coreOptions =
  [ Option [] ["specialize-limit"]
    "Maximum number of instances to generate for a recursive specialization group."
    $ ReqArg "N" \s o ->
      case reads s of
        [(n,"")] | n >= 0 -> Right o { optMaxSpecializations = n }
        _ -> Left "The specialization limit must be a non-negative integer."

  , Option [] ["entry"]
    "Generate a library containg this parser."
    $ ReqArg "[MODULE.]NAME"
      \s o -> Right o { optEntries = s : optEntries o }

  , Option [] ["determinize"]
    "Determinize core"
    $ NoArg \o -> Right o { optDeterminize = True }

  , Option [] ["keep-match"]
    "Do not remove mathcing constructs"
    $ NoArg \o -> Right o { optNoMatch = False }

  , Option [] ["no-shrink-biased"]
    "Do not try to shrink the scope of biased choice."
    $ NoArg \o -> Right o { optShrinkBiased = False }

  , Option [] ["no-case-of-case"]
    "Do not try to eliminate case of case."
    $ NoArg \o -> Right o { optInlineCaseCase = False }

  , Option [] ["inline"]
    "Do aggressive inlining on Core"
    $ NoArg \o -> Right o { optInline = True }

  , Option [] ["inline-this"]
    "Inline this decl"
    $ ReqArg "[MODULE.]NAME" \s o ->
      Right o { optInline = True, optInlineThis = s : optInlineThis o }

  , Option [] ["strip-fail"]
    "Strip failure nodes in Core"
    $ NoArg \o -> Right o { optStripFail = True }

  , Option [] ["no-loops"]
    "Remove loops in Core"
    $ NoArg \o -> Right o { optNoLoops = True }
    
  , Option [] ["no-bitdata"]
    "Remove bitdata in Core"
    $ NoArg \o -> Right o { optNoBitdata = True }
  
  , Option [] ["spec-types"]
    "Specialise types"
    $ NoArg \o -> Right o { optSpecTys = True }

  , Option [] ["no-core-check"]
    "Do not validate Core"
    $ NoArg \o -> Right o { optCheckCore = False }

  ]


vmOptions :: [OptDescr Options]
vmOptions =
  [ Option [] ["vm-no-mm"]
    "Don't do memory management."
    $ NoArg \o -> Right o { optVM_do_mm = False }
  ]

--------------------------------------------------------------------------------

dispatchCommand :: Options -> IO Options
dispatchCommand opts =
  impliedOptions <$>
  case reverse (optParams opts) of
    p : ps | Just spec <- lookup p commands -> cmdMaybeHelp opts spec ps
    [file] | takeExtension file == ".test" -> getOptionsFromFile file
           | otherwise -> cmdMaybeHelp opts cmdDumpOptions [file]
    _ -> dumpUsage options >> exitSuccess


cmdMaybeHelp :: Options -> CommandSpec -> [String] -> IO Options
cmdMaybeHelp dflt (updDflt, spec) args =
  do opts <- case getOptsFrom (updDflt dflt) spec args of
               Left (GetOptException err) -> reportUsageError spec err
               Right a  -> pure a
     case optCommand opts of
       ShowHelp ->
         do dumpUsage spec
            exitSuccess
       _ -> pure opts

getOptions :: IO Options
getOptions = getOptions' =<< getArgs

getOptions' :: [String] -> IO Options
getOptions' args =
  do opts <- cmdMaybeHelp defaultOptions (id,options) args
     dispatchCommand opts

getOptionsFromFile :: FilePath -> IO Options
getOptionsFromFile file =
  do inp <- readFile file
     getOptions' (filter (not . null) (lines inp))

throwOptError :: [String] -> IO a
throwOptError err = throwIO (GetOptException err)

impliedOptions :: Options -> Options
impliedOptions opts0 =
  case optBackend opts of
    UseCore -> noTCUnbiased
    _ ->
      case optCommand opts of
        DumpRaw         -> opts
        DumpResolve     -> opts
        DumpTC          -> opts
        DumpTypes       -> opts
        DumpSpec        -> opts
        DumpCore        -> noTCUnbiased
        DumpVM          -> noTCUnbiased
        DumpGraph {}    -> opts
        DumpGen         -> opts
        CompileHS       -> opts
        CompileCPP      -> noTCUnbiased
        CompileRust     -> noTCUnbiased
        Interp {}       -> opts
        JStoHTML        -> opts
        ShowHelp        -> opts
        SaveRtsRust     -> opts

  where
  opts = if optNoWarnUnbiased opts0
          then opts0 { optNoWarnUnbiasedFront = True }
          else opts0
  noTCUnbiased = opts { optNoWarnUnbiasedFront = True }



--------------------------------------------------------------------------------




--------------------------------------------------------------------------------
-- Utilities

simpleCommand :: Command -> ArgDescr Options
simpleCommand x = NoArg \o -> Right o { optCommand = x }

helpOption :: OptDescr Options
helpOption =
  Option ['h'] ["help"]
  "Show this help"
  $ simpleCommand ShowHelp

optWithDDL :: OptSpec Options
optWithDDL = optSpec
  { progParamDocs = [ ("FILE", "The DDL specification to process.") ]
  , progParams    = \s o -> Right o { optParserDDL = Just s }
  }

colonSplitText :: String -> (Text, Maybe String)
colonSplitText a = (fromString x, xs)
  where (x,xs) = colonSplit a

colonSplit :: String -> (String, Maybe String)
colonSplit a =
  case break (== ':') a of
    (xs,ys) -> (xs, case ys of
                      _ : more -> Just more
                      _        -> Nothing)
