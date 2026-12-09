{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | This module contains the worker thread, i.e., the thread which
-- does all the parsing and type checking.
{-# LANGUAGE DeriveFunctor #-}
module Daedalus.LSP.Worker
  ( requestProcess,
    requestProcessCurrent,
    requestTokenizeCurrent,
    worker
  ) where

import           Control.Concurrent            (threadDelay)
import           Control.Concurrent.Async      (Async, async, cancel)
import           Control.Concurrent.STM        (atomically, readTChan,
                                                writeTChan, writeTVar)
import           Control.Exception             (try, IOException)
import           Control.Lens                  hiding ((<.>))
import           Control.Monad                 (filterM, forever, void)
import           Control.Monad.State
import           Data.Either                   (partitionEithers)
import           Data.Foldable                 (traverse_)
import           Data.Map                      (Map)
import qualified Data.Map                      as Map
import           Data.Set                      (Set)
import qualified Data.Set                      as Set
import           Data.Text                     (Text)
import qualified Data.Text                     as Text
import qualified Data.Text.IO                  as Text
import           System.FilePath
import           System.Log.Logger             (debugM)
import           System.Directory              (doesFileExist, makeAbsolute)

import           Daedalus.AST                  (Import (..), Module (..))
import           Daedalus.Module               (pathToModuleName,
                                                resolveModulePath)
import           Daedalus.Panic
import           Daedalus.Parser               (parseFromTokens)
import           Daedalus.Parser.Lexer         (Lexeme, Token, lexer)
import           Daedalus.Pass                 (PassM, PassState, runPassM')
import           Daedalus.PP                   hiding ((<.>))
import           Daedalus.Rec                  (Rec (..), forgetRecs, topoOrder)
import           Daedalus.Scope                (GlobalScope, resolveModule)
import           Daedalus.SourceRange
import           Daedalus.Type                 (inferRules)
import           Daedalus.Type.AST             (Located (..), ModuleName,
                                                TCModule (..), TCTyDecl,
                                                TCTyName, declTypeOf,
                                                tcDeclName, tctyName)
import           Daedalus.Type.Monad           (RuleEnv, TCConfig (..),
                                                runMTypeM)


import           Language.LSP.Diagnostics      (partitionBySource)
import           Language.LSP.Protocol.Types   (Diagnostic (..))
import qualified Language.LSP.Protocol.Types   as J
import           Language.LSP.Server           (getVirtualFile,
                                                getConfig, publishDiagnostics,
                                                runLspT)
import           Language.LSP.VFS              (virtualFileText,
                                                virtualFileVersion)

import           Daedalus.LSP.Diagnostics
import           Daedalus.LSP.Monad



-- -----------------------------------------------------------------------------
-- Asking the worker thread to do something

requestProcess :: ServerState -> J.NormalizedUri -> J.Int32 -> Int -> IO ()
requestProcess sst uri version delay = do
  m_txt <- runLspT (lspEnv sst) $ do
    mdoc <- getVirtualFile uri
    case mdoc of
      -- Can we race the req. handler thread?  It is possible to
      -- imagine that if the reactor is a bit slow then the server
      -- might update the doc before we start, so we check here and do
      -- nothing if we are out of date.

      Just vf | version == virtualFileVersion vf ->
                pure (Just (virtualFileText vf))
      _ -> do
        liftIO $ debugM "reactor.requestProcess" "Requested version is out of date"
        pure Nothing

  traverse_ sendReq m_txt
  where
    sendReq txt = atomically $
      writeTChan (workerChan sst) (ProcessReq uri version delay txt)

requestProcessCurrent :: ServerState -> J.NormalizedUri -> Int -> IO ()
requestProcessCurrent sst uri delay = do
  m_doc <- runLspT (lspEnv sst) $ do
    mdoc <- getVirtualFile uri
    pure $ (\vf -> (virtualFileVersion vf, virtualFileText vf)) <$> mdoc
  traverse_ sendReq m_doc
  where
    sendReq (version, txt) = atomically $
      writeTChan (workerChan sst) (ProcessReq uri version delay txt)

requestTokenizeCurrent :: ServerState -> J.NormalizedUri -> IO ()
requestTokenizeCurrent sst uri = do
  m_doc <- runLspT (lspEnv sst) $ do
    mdoc <- getVirtualFile uri
    pure $ (\vf -> (virtualFileVersion vf, virtualFileText vf)) <$> mdoc
  traverse_ sendReq m_doc
  where
    sendReq (version, txt) = atomically $
      writeTChan (workerChan sst) (TokenizeReq uri version txt)

-- The workflow is this:
-- 1. A message comes in telling us about a change to a file
-- 2. We set a wakeup for later (to debounce)
-- 3. Upon a wakeup, we lex the module

-- Notes:
-- + Parsing and {scope,type}checking occur only save, rather than on file change.
-- + When a dep. changes we need to rescope at least, as Names will have changed
-- + We don't expose stale results, although this might be preferable (i.e., we forget old results)
-- + There aren't going to be that many modules, we can be a bit naive in the algorithms.
-- + We shouldn't repeat work mainly to avoid flooding the client.

-- -----------------------------------------------------------------------------
-- Pass status

resetPassStatus :: PassStatus a -> PassStatus a
resetPassStatus = set statusChanged False

-- Used for when a previous pass failed, this is called on the later
-- ones so that future invocations will send proper diagnostics
cleanPassState :: Bool -> PassStatus a -> PassStatus a
cleanPassState True  (PassStatus _ NotStarted) = PassStatus False NotStarted
cleanPassState False (PassStatus _ ErrorStatus) = PassStatus False ErrorStatus
cleanPassState ok _ = PassStatus True (if ok then NotStarted else ErrorStatus)

emptyPassStatus :: PassStatus a
emptyPassStatus = PassStatus False NotStarted

-- Clean up after a pass has finished (tokenize resets the state anyway).

parsePostCleanup,scopePostCleanup, tcPostCleanup :: Bool -> (ModuleState -> ModuleState)

parsePostCleanup ok = over msScopeRes (cleanPassState ok) . scopePostCleanup ok
scopePostCleanup ok = over msTCRes (cleanPassState ok) . tcPostCleanup ok
tcPostCleanup _ok = id -- Nothing to do

resetModulePassStatus :: ModuleState -> ModuleState
resetModulePassStatus =
  over msTokens resetPassStatus
  . over msParsedModule resetPassStatus
  . over msScopeRes resetPassStatus
  . over msTCRes resetPassStatus

markModuleChanged :: ModuleState -> ModuleState
markModuleChanged =
  over msTokens (set statusChanged True)
  . over msParsedModule (set statusChanged True)
  . over msScopeRes (set statusChanged True)
  . over msTCRes (set statusChanged True)

-- -----------------------------------------------------------------------------
-- Worker monad

-- Private to the worker
data WorkerState =
  WorkerState { _wsModules     :: ModuleStates
              , _wsDiagnostics :: Map ModuleSource [Diagnostic]
              , _wsTokenizeTimerThread :: Maybe (Async ())
              , _wsProcessTimerThread :: Maybe (Async ())
              , _wsPassState   :: PassState -- for running the passes in Daedalus
              }

makeLenses ''WorkerState

initWorkerState :: PassState -> WorkerState
initWorkerState = WorkerState mempty mempty Nothing Nothing

newtype WorkerM a = WorkerM { getWorkerM :: StateT WorkerState IO a }
  deriving (Applicative, Functor, Monad
           , MonadState WorkerState
           , MonadIO)

runWorkerM :: WorkerM a -> WorkerState -> IO (a, WorkerState)
runWorkerM m = runStateT (getWorkerM m)

liftPassM :: PassM a -> WorkerM a
liftPassM p = do
  pState <- use wsPassState
  liftIO $ runPassM' pState p

-- -----------------------------------------------------------------------------
-- Helpers

addDiagnostic :: ModuleSource -> [Diagnostic] -> WorkerM ()
addDiagnostic ms ds =
  modifying wsDiagnostics (Map.insertWith (<>) ms ds)

data StatusAtError = MissingModule ModuleName
                   | PassPost    ModuleName

instance PP StatusAtError where
  pp (MissingModule mn) = "Module '" <> pp mn <> "' could not be found"
  pp (PassPost    mn) = "Module '" <> pp mn <> "' contains errors"

statusAt :: Lens' ModuleState (PassStatus a) ->
            ModuleName ->
            WorkerM (Bool, Either StatusAtError a)
statusAt l mn = do
  m_ms <- use (wsModules . at mn)
  case m_ms of
    Just ms
      | FinishedStatus r <- ms ^. l . passStatus
        -> pure (ms ^. l . statusChanged, Right r)
      | otherwise -> pure (ms ^. l . statusChanged, Left (PassPost mn))
    -- FIXME: is False right here?
    _ -> pure (False, Left (MissingModule mn))


-- This is used to coordinate execution of passes -- we run this for
-- every module and every pass, but the pass only gets run if a
-- dep. of the pass has changed, i.e. the previous pass succeeded, or
-- some import has changed.

runIfNeeded :: forall a a'. Lens' ModuleState (PassStatus a) ->
               Lens' ModuleState (PassStatus a') ->
               (Bool -> ModuleState -> ModuleState) ->
               (a' -> [Import]) ->
               (ModuleName -> ModuleSource -> a' -> [a] ->
                WorkerM (Either [Diagnostic] a, [Diagnostic])) ->
               ModuleName ->
               WorkerM ()
runIfNeeded l prevl cleanup deps doIt mn = do
  (cm, e_m) <- statusAt prevl mn
  m_mst <- use (wsModules . at mn)
  case (e_m, m_mst) of
    -- not much we can do if the previou pass failed.  That pass should have
    -- cleaned up the state.
    (Left _,  _) -> pure ()
    -- Probably shouldn't happen?
    (_, Nothing) -> pure ()

    (Right m, Just mst) -> do
      let ms = mst ^. msSource
          imps = deps m
          addLoc m' = over _Left (\a -> Located { thingRange = importRange m'
                                                , thingValue = a
                                                })
          getStatus m' = over _2 (addLoc m') <$> statusAt l (importModule m')

      (depcs, e_depvs) <- unzip <$> traverse getStatus imps

      let rerun = or (cm : depcs) -- has any dep changed, or have we never run.

      case (rerun, partitionEithers e_depvs) of
        -- Nothing has changed, so do nothing
        (False, _)      -> pure ()

        -- Something has changed, and all deps are available
        (_, ([], depvs)) -> do
          (e_v,warnings) <- doIt mn ms m depvs
          addDiagnostic ms warnings
          case e_v of
            Left err -> do
              -- FIXME: should we compare errors or something?
              setStatus False $ PassStatus True ErrorStatus
              addDiagnostic ms err

            Right r -> do
              setStatus True $ PassStatus True (FinishedStatus r)
              addDiagnostic ms [] -- clear diagnostics, at least for this pass

        -- Something has changed, but a dep is missing, so we report
        -- anyway (this might send spurious updates, but it should be
        -- infrequent).
        (_, (errs, _)) -> do
          setStatus False $ PassStatus True ErrorStatus
          addDiagnostic ms (map (makeDiagnosticL J.DiagnosticSeverity_Error) errs)
  where
    setStatus :: Bool -> PassStatus a -> WorkerM ()
    setStatus ok x = wsModules . ix mn %= (set l x . cleanup ok)

moduleSourceToDir :: ModuleSource -> FilePath
moduleSourceToDir (ClientModule uri _) =
  case J.uriToFilePath (J.fromNormalizedUri uri) of
    Just fsrc -> fst (pathToModuleName fsrc)
    Nothing -> panic "Couldn't get filename" []
moduleSourceToDir (FileModule file) = takeDirectory file

-- ----------------------------------------------------------------------------------------
-- Lexing

addModule :: FilePath -> ModuleSource -> Text -> WorkerM ()
addModule filename ms txt = do
  let toks = lexer (Text.pack filename) txt
      toksSt = PassStatus True (FinishedStatus toks)
      mn = snd (pathToModuleName filename)

  wsModules . at mn .=
      Just (ModuleState ms toksSt
                        emptyPassStatus emptyPassStatus emptyPassStatus)

-- | Try to resolve and read an imported module using the configured search
-- paths. A 'Left' result means the file could not be read, and no changes were
-- made to the worker state.
addModuleFromFile :: ServerState -> ModuleSource -> ModuleName ->
                     WorkerM (Either IOException ())
addModuleFromFile sst importer mn = do
  cfg <- liftIO $ runLspT (lspEnv sst) getConfig
  let paths = searchPaths cfg
      importerDir = moduleSourceToDir importer
      roots = case workspaceRoots sst of
                [] -> [importerDir]
                rs -> rs
      resolvePath path
        | isAbsolute path = [path]
        | otherwise       = map (</> path) roots
      modulePaths = importerDir : concatMap resolvePath paths
  fileE <- liftIO $ try $ do
    mFilename <- resolveModulePath modulePaths mn
    traverse (\filename -> do
                absoluteFilename <- makeAbsolute filename
                txt <- Text.readFile absoluteFilename
                pure (absoluteFilename, txt))
             mFilename
  case fileE of
    Left e -> pure (Left e)
    Right Nothing -> pure (Right ())
    Right (Just (filename, txt)) ->
      Right <$> addModule filename (FileModule filename) txt

addModuleFromRequest :: J.NormalizedUri -> J.Int32 -> Text -> WorkerM ()
addModuleFromRequest uri version txt = do
  let ms = ClientModule uri version
      filename = case J.uriToFilePath (J.fromNormalizedUri uri) of
        Just fp -> fp
        Nothing -> panic "Couldn't get filename" []
  addModule filename ms txt

stripModuleTokens :: FilePath -> WorkerM ()
stripModuleTokens filename = do
  let mn = snd (pathToModuleName filename)
  mods <- use wsModules
  case mods ^. at mn of
    Nothing -> pure ()
    Just mState ->
      let mState' = mState { _msTokens = emptyPassStatus }
       in wsModules . at mn .= Just mState'

stripModuleTokensFromRequest :: J.NormalizedUri -> WorkerM ()
stripModuleTokensFromRequest uri = do
  let filename = case J.uriToFilePath (J.fromNormalizedUri uri) of
        Just fp -> fp
        Nothing -> panic "stripModuleTokensFromRequest" ["Couldn't get filename"]
  stripModuleTokens filename

-- ----------------------------------------------------------------------------------------
-- Parsing

-- | Ensure all modules are parsed (or parsing has been attempted) and
-- all imports have been loaded.  Note that after this, a missing
-- import means that the file itself was missing.

parseAll :: ServerState -> WorkerM ()
parseAll sst = do
  allMods <- use (wsModules . to Map.keysSet)
  go allMods
  where
    go :: Set ModuleName -> WorkerM ()
    go wl | Just (mn, wl') <- Set.minView wl = do
              m_ms <- use (wsModules . at mn)
              case m_ms of
                Nothing  -> go wl'
                Just mst -> goOne (mst ^. msSource) mn wl'
    -- wl is empty
    go _wl = pure ()

    goOne ms mn wl' = do
      runIfNeeded msParsedModule msTokens parsePostCleanup
                  (const []) parseModule mn
      (_, e_m) <- statusAt msParsedModule mn
      let allImps = either (const mempty) (map importModule . moduleImports) e_m
      newImps <- filterM (\mn' -> use (wsModules . to (Map.notMember mn'))) allImps
      -- Tokenize the new modules and add to state. We can safely ignore `Left`
      -- results from `addModuleFromFile` - if we fail to populate the worker
      -- state with information about a module we tried to import, it will just
      -- be (correctly) reported as missing in subsequent interactions.
      traverse_ (addModuleFromFile sst ms) newImps
      go (Set.union wl' (Set.fromList newImps))

-- Parse the module and ensure that any deps. are at least in the process of being loaded.
parseModule :: ModuleName -> ModuleSource -> [Lexeme Token] -> a ->
               WorkerM (Either [Diagnostic] Module,[Diagnostic])
parseModule mn ms toks _ignored =
  pure (over _Left toDiagnostics (parseFromTokens (Text.pack fsrc) mn toks), [])
  where
    fsrc = case ms of
             ClientModule uri _version ->
               case J.uriToFilePath (J.fromNormalizedUri uri) of
                 Just fp -> fp
                 Nothing -> panic "Couldn't get filename" []
             FileModule file -> file

-- -----------------------------------------------------------------------------
-- Cycles + Scope

recToEither :: Rec a -> Either a [a]
recToEither (NonRec a) = Left a
recToEither (MutRec b) = Right b

-- | Returns an ordering on modules, along with any SCCs.
orderModules :: ModuleStates -> [Rec ModuleName]
orderModules mods = map (fmap moduleName) $ topoOrder order parsed
  where
    order m = (moduleName m, Set.fromList (map importModule (moduleImports m)))
    parsed  = [ m | ms <- Map.elems mods
                  , FinishedStatus m <- [ ms ^. msParsedModule . passStatus ] ]
    -- ordered = 

    -- (nonrec, recs) = partitionEithers (map recToEither ordered)
    -- allRecs = Set.fromList (map moduleName (concat recs))

    -- mkOkR okR []       = okR
    -- mkOkR okR (m : ms)
    --   | moduleName m `Set.member` allRecs       = mkOkR okR ms
    --   | all (\mn -> thingValue mn `member` okR) (moduleImports m) = mkOkR (moduleName m : okR) ms
    --   | otherwise = mkOkR okR ms

scopeAll :: WorkerM [ModuleName]
scopeAll = do
  ordered <- use (wsModules . to orderModules)
  traverse_ go ordered
  let (nonrecs, _recs) = partitionEithers (map recToEither ordered)
  pure nonrecs
  where
    -- Module is non-cyclic, we need to scope the module    
    go (NonRec m) =
      runIfNeeded msScopeRes msParsedModule scopePostCleanup
                  moduleImports scopeModule m

    -- Cyclic import in these modules, update as required.
    -- 'runIfNeeded' would also report an error, but we want an
    -- explicit cycle error.
    go (MutRec mns) = traverse_ (cycleError mns) mns

    cycleError mns mn = do
      let err = "Cyclic imports with " <> hsep (punctuate ", " (map pp mns))
          diag lmn = makeDiagnosticText J.DiagnosticSeverity_Error (sourceRangeToRange (importRange lmn))
                                        (Text.pack (show err))
      m_mst <- use (wsModules . at mn)
      case m_mst of
        -- should always trigger
        Just mst | FinishedStatus m <- mst ^. msParsedModule . passStatus -> do
                     let diags = [ diag mn' | mn' <- moduleImports m
                                            , importModule mn' `elem` mns ]
                     addDiagnostic (mst ^. msSource) diags


        _  -> pure () -- Shouldn't happen

scopeModule :: ModuleName -> ModuleSource -> Module -> [(a, GlobalScope)] ->
               WorkerM (Either [Diagnostic] (Module, GlobalScope), [Diagnostic])
scopeModule _mn _ms m deps =
  (,[]) . over _Left toDiagnostics <$> liftPassM (resolveModule scope m)
  where
    scope = mconcat (map snd deps)

-- -----------------------------------------------------------------------------
-- Type checking

tcAll :: [ModuleName] -> WorkerM ()
tcAll = traverse_ go
  where
    go = runIfNeeded msTCRes msScopeRes tcPostCleanup
                     (moduleImports . fst) tcModule

tcModule :: ModuleName -> ModuleSource -> (Module, a) -> [(b, RuleEnv, Map TCTyName TCTyDecl)] ->
            WorkerM (Either [Diagnostic] (TCModule SourceRange, RuleEnv, Map TCTyName TCTyDecl)
                    , [Diagnostic]
                    )
tcModule _mn _ms (m, _) deps = do
  let conf = TCConfig { tcConfTypes = importDecls
                      , tcConfDecls = importRules
                      , tcConfWarn  = const True
                      }
  e_r <- liftPassM (runMTypeM conf (inferRules m))
  pure $ case e_r of
    Left err  -> (Left (toDiagnostics err), [])
    Right (tcm,warnings) -> (Right (tcm, mkRules tcm, mkTDecls tcm),
                                    concatMap toDiagnostics warnings)
  where
    -- Copied from Driver, more or less.
    -- All deps.
    mkTDecls m' =
      foldr (\d -> Map.insert (tctyName d) d)
            importDecls
            (forgetRecs (tcModuleTypes m'))

    -- Just this module
    mkRules m' = Map.fromList [ (tcDeclName d, declTypeOf d)
                              | d <- forgetRecs (tcModuleDecls m')
                              ]

    importDecls = mconcat tcdecls
    importRules = mconcat rules
    
    (_, rules, tcdecls) = unzip3 deps

-- -----------------------------------------------------------------------------
-- Worker thread

cancelTokenTimer :: WorkerM ()
cancelTokenTimer = do
  m_a <- use wsTokenizeTimerThread
  void $ liftIO $ traverse cancel m_a
  wsTokenizeTimerThread .= Nothing

startTokenTimer :: ServerState -> J.NormalizedUri -> J.Int32 -> Text -> WorkerM ()
startTokenTimer sst uri ver txt = do
  cancelTokenTimer
  a <- liftIO $ async $ do
    let delayMicros = 100_000
    threadDelay delayMicros
    atomically $ writeTChan (workerChan sst) (FinishTokenizeReq uri ver txt)
  wsTokenizeTimerThread .= Just a

cancelProcessTimer :: WorkerM ()
cancelProcessTimer = do
  m_a <- use wsProcessTimerThread
  void $ liftIO $ traverse cancel m_a
  wsProcessTimerThread .= Nothing

startProcessTimer :: ServerState -> Int -> WorkerM ()
startProcessTimer sst ms = do
  cancelProcessTimer
  a <- liftIO $ async $ do
    threadDelay (ms * 1000)
    atomically $ writeTChan (workerChan sst) FinishProcessReq
  wsProcessTimerThread .= Just a

publishDiags :: ServerState -> WorkerM ()
publishDiags sst = do
  allDiags <- use wsDiagnostics
  wsDiagnostics .= mempty
  traverse_ go (Map.toList allDiags)
  where
    go :: (ModuleSource, [Diagnostic]) -> WorkerM ()
    go (ms, diags) = 
      -- We don't send diags for non-client files (maybe we should?)
      case ms of
        FileModule {} -> pure ()
        ClientModule uri ver -> do
          let maxNDiags = 100
          void $ liftIO $ runLspT (lspEnv sst) $
            publishDiagnostics maxNDiags uri (Just ver) (partitionBySource diags)

worker :: ServerState -> IO ()
worker sst = void $ runWorkerM go (initWorkerState (passState sst))
  where
    go = forever $ do
      req <- liftIO $ atomically $ readTChan (workerChan sst)
      case req of
        ProcessReq uri ver delay txt -> do
          addModuleFromRequest uri ver txt
          publishModules
          startProcessTimer sst delay

        TokenizeReq uri ver txt -> do
          liftIO $ debugM "worker" "considering tokenization"
          -- To prevent the server from publishing stale token information, we
          -- delete existing information from the server before tokenizing anew.
          -- This implies the server may want/need to wait for token information
          -- to become available when responding to a semantic token request;
          -- see `Daedalus.LSP.LanguageFeatures.semanticTokens` for how we
          -- approach this partiality.
          stripModuleTokensFromRequest uri
          publishModules
          startTokenTimer sst uri ver txt

        FinishTokenizeReq uri ver txt -> do
          liftIO $ debugM "worker" "starting tokenization"
          addModuleFromRequest uri ver txt
          publishModules

        ClosedReq uri -> do
          let mFilename = J.uriToFilePath (J.fromNormalizedUri uri)
              mModuleName = snd . pathToModuleName <$> mFilename
          cancelProcessTimer
          case (mFilename, mModuleName) of
            (Just filename, Just mn) -> do
              exists <- liftIO $ doesFileExist filename
              if exists
                then do
                  txt <- liftIO $ Text.readFile filename
                  addModule filename (FileModule filename) txt
                else wsModules . at mn .= Nothing
            _ -> pure ()
          modifying wsModules (fmap markModuleChanged)
          runPasses
          publishModules
          publishDiags sst
          
        FinishProcessReq -> do
          cancelProcessTimer
          runPasses
          publishModules
          publishDiags sst
          -- reset the changed status of all pass state.
          modifying wsModules (fmap resetModulePassStatus)

        ReconfigureReq -> do
          cancelProcessTimer
          modifying wsModules
            (fmap markModuleChanged . Map.filter (not . isFileModule . view msSource))
          runPasses
          publishModules
          publishDiags sst
          modifying wsModules (fmap resetModulePassStatus)

    runPasses = do
      parseAll sst
      mns <- scopeAll
      tcAll mns
    
    -- Make, e.g., tokens available to other parts of the server
    publishModules = do
      mods <- use wsModules
      liftIO $ atomically $ writeTVar (moduleStates sst) mods
      
