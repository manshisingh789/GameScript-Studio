module GUI.App (runGui) where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, try)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Data.Char (chr, toUpper)
import Data.List (find)
import Data.IORef
import qualified Data.Map as Map
import qualified Graphics.UI.Threepenny as UI
import Graphics.UI.Threepenny.Core
import qualified Graphics.UI.Threepenny.Timer as UITimer

import AST (EventSpec(..), Ident)
import VM.EventTrigger (CompiledProgram(..))
import VM.Stack (Value(..))
import StateGraph (StateMachine(..), extractMachines)
import StateGraphView (machinesHtml)
import Simulation.SimState
import VM.VM (VarEnv, VMState(..), execLoopWithTrace, defaultHostEnv, initVMState, handlerEnd)

import Compiler
  ( CompilationResult(..)
  , PipelineStages(..)
  , compileStagesTimed
  )

import Statistics.CompilationStats
  ( CompilationStats(..)
  , countLogicalLines
  , countTokens
  , countASTNodes
  , countBytecodeInstructions
  )

import GUI.CompilationStatsPanel

import GUI.EditorPanel
import GUI.TokenViewer
import GUI.ASTViewer
import GUI.BytecodeViewer
import GUI.StackTraceViewer
import GUI.SimulationViewer
import GUI.LinkPanel                      -- synchronized highlighting panel
import LinkBuild (buildLinkTable)         -- builds the Source/Token/AST link table
import SourceLink (Selection(..))         -- SelCode etc. for VM-step highlighting
import GUI.ErrorPanel                     -- stage indicator + error visualization
import GUI.ApiExplorer                    -- native engine API explorer
import GUI.DocumentationPanel
import ErrorReport (PipelineOutcome(..), buildReport)

import VM.StepControl
  ( ExecMode(..)
  , StepController(..)
  , VMSnapshot(..)
  , initStepController
  , snapshotVM
  )

import VM.ExecutionWorker
  ( ExecutionCommand(..)
  , ExecutionWorker
  , createExecutionWorker
  , sendExecutionCommand
  )

data TraceUpdate
  = LiveFrame VMState
  | SimUpdate SimState
  | FinalFrame [String]

-- | Per state-machine variable: (current value, last transition taken).
type GraphMemory = Map.Map Ident (Int, Maybe (Int, Int))

-- | The script shown in the editor the very first time the server is
-- launched, before anyone has typed anything.
demoSource :: String
demoSource = unlines
  [ "let x = 5"
  , "on key_press SPACE: {"
  , "  player.jump()"
  , "}"
  ]

-- | Grid dimensions for the throwaway simulation world built each
-- time a script is run from the GUI.
simWidth, simHeight :: Int
simWidth  = 10
simHeight = 8

-- | Launch the GUI: builds the editor and all viewer panels, lays them
-- out on the page, and wires the "Compile" button to run the full real
-- pipeline exactly once per click via Compiler.compileStagesTimed.
--
-- Persistence: 'savedSourceRef' is created exactly once, before
-- 'startGUI' is called, so a page refresh reopens with whatever you
-- last typed. This only lasts as long as the server process runs.
runGui :: IO ()
runGui = do
  savedSourceRef <- newIORef demoSource
  savedVarEnvRef <- newIORef Map.empty
  let guiConfig = defaultConfig { jsStatic = Just "www" }
  startGUI guiConfig (setup savedSourceRef savedVarEnvRef)

setup :: IORef String -> IORef VarEnv -> Window -> UI ()
setup savedSourceRef savedVarEnvRef window = do
  void $ return window # set UI.title "LumenScript Studio"
  UI.addStyleSheet window "/ast.css"

  initialSource <- liftIO $ readIORef savedSourceRef

  editor           <- createEditorPanel initialSource
  tokenViewer      <- createTokenViewer (epSourceArea editor)
  astViewer        <- createASTViewer
  bytecodeViewer   <- createBytecodeViewer
  stackTraceViewer <- createStackTraceViewer
  simulationViewer <- createSimulationViewer
  linkPanel        <- createLinkPanel
  errorPanel       <- createErrorPanel (epSourceArea editor)
  apiExplorer      <- createApiExplorer (epSourceArea editor)
  documentation <- createDocumentationPanel
  void $ element (dpRoot documentation) # set UI.style [("display", "none")]
  compilationStatsPanel <- setupCompilationStatsPanel
  traceQueueRef <- liftIO $ newIORef []
  compiledProgramRef <- liftIO $ newIORef Nothing
  simStateRef <- liftIO $ newIORef (initSimState simWidth simHeight Map.empty)
  executionWorkerRef <- liftIO $ newIORef Nothing

  -- State machine view: extracted machines, per-variable memory, and panel.
  machinesRef <- liftIO $ newIORef ([] :: [StateMachine])
  graphMemRef <- liftIO $ newIORef (Map.empty :: GraphMemory)
  graphBody   <- UI.div # set UI.html "<i>Compile a script to see its state machine.</i>"
  graphHdr    <- UI.h2  # set UI.text "State Machine View"
  graphRoot   <- UI.div #+ [element graphHdr, element graphBody]

  timerAction <- UI.timer
  void $ pure timerAction # set UITimer.interval 16
  on UITimer.tick timerAction $ \_ -> do
    next <- liftIO $ atomicModifyIORef' traceQueueRef popTraceUpdate
    case next of
      Nothing -> pure ()
      Just (LiveFrame state) -> do
        updateStackTraceViewer stackTraceViewer (formatLiveStackTrace state)
        selectInLinkPanel linkPanel (SelCode (vmPC state))
      Just (SimUpdate state) -> do
        updateSimulationViewer simulationViewer state
        updateApiExplorerLive apiExplorer (simWorld state)
        machines <- liftIO $ readIORef machinesRef
        refreshStateGraph graphBody graphMemRef machines (simVars state)
      Just (FinalFrame lines') ->
        updateStackTraceViewer stackTraceViewer lines'
  UITimer.start timerAction

  body <- getBody window
  editorSurface <- UI.div
    # set UI.style [("display", "block")]
    #+ [ element (epRoot editor)
       , element (cspContainer compilationStatsPanel)
       , element (xpRoot errorPanel)
       , element (axRoot apiExplorer)
       , element (lpRoot linkPanel)
       , element (tvRoot tokenViewer)
       , element (avRoot astViewer)
       , element (bvRoot bytecodeViewer)
       , element (svRoot stackTraceViewer)
       , element (simRoot simulationViewer)
       , element graphRoot
       ]
  editorButton <- UI.button # set UI.text "Editor"
  manualButton <- UI.button # set UI.text "Language Manual"
  setActiveView editorButton True
  setActiveView manualButton False
  viewNav <- UI.div
    # set UI.style [("display", "flex"), ("gap", "8px"), ("margin-bottom", "12px")]
    #+ [element editorButton, element manualButton]
  void $ pure body #+
    [ element viewNav
    , element editorSurface
    , element (dpRoot documentation)
    ]

  on UI.click editorButton $ \_ -> do
    void $ element editorSurface # set UI.style [("display", "block")]
    void $ element (dpRoot documentation) # set UI.style [("display", "none")]
    setActiveView editorButton True
    setActiveView manualButton False
  on UI.click manualButton $ \_ -> do
    void $ element editorSurface # set UI.style [("display", "none")]
    void $ element (dpRoot documentation) # set UI.style [("display", "block")]
    setActiveView editorButton False
    setActiveView manualButton True

  -- Save the textarea's content whenever it changes, not just on Compile.
  on UI.valueChange (epSourceArea editor) $ \_ -> do
    current <- get UI.value (epSourceArea editor)
    liftIO $ writeIORef savedSourceRef current

  -- Moving the caret / selecting text highlights linked tokens, AST
  -- nodes and instructions in the Pipeline Link panel.
  on UI.keyup (epSourceArea editor) $ \_ ->
    syncFromEditor linkPanel (epSourceArea editor)
  on UI.click (epSourceArea editor) $ \_ ->
    syncFromEditor linkPanel (epSourceArea editor)

  let triggerKey keyCode = do
        compiled <- liftIO $ readIORef compiledProgramRef
        case compiled of
          Nothing -> pure ()
          Just prog ->
            case browserKeyName keyCode >>= matchingKeyName prog of
              Nothing -> pure ()
              Just keyName -> do
                liftIO $ stepEventWithTrace simStateRef prog (KeyPress keyName)
                  (enqueueTraceUpdate traceQueueRef . LiveFrame)
                currentState <- liftIO $ readIORef simStateRef
                liftIO $ enqueueTraceUpdate traceQueueRef (SimUpdate currentState)

  on UI.keydown body triggerKey

  on UI.click (epStepButton editor) $ \_ -> do
    maybeWorker <- liftIO $ readIORef executionWorkerRef
    case maybeWorker of
      Nothing ->
        void $ element (epStatus editor)
          # set UI.text "Compile a program before stepping."
      Just worker -> do
        liftIO $ sendExecutionCommand worker StepCommand
        void $ element (epStatus editor)
          # set UI.text "Executed one instruction. Execution is paused."

  on UI.click (epRunButton editor) $ \_ -> do
    maybeWorker <- liftIO $ readIORef executionWorkerRef
    case maybeWorker of
      Nothing ->
        void $ element (epStatus editor)
          # set UI.text "Compile a program before running."
      Just worker -> do
        liftIO $ sendExecutionCommand worker RunCommand
        void $ element (epStatus editor)
          # set UI.text "Execution is running."

  on UI.click (epPauseButton editor) $ \_ -> do
    maybeWorker <- liftIO $ readIORef executionWorkerRef
    case maybeWorker of
      Nothing ->
        void $ element (epStatus editor)
          # set UI.text "No active program to pause."
      Just worker -> do
        liftIO $ sendExecutionCommand worker PauseCommand
        void $ element (epStatus editor)
          # set UI.text "Execution is paused."

  on UI.click (epResetButton editor) $ \_ -> do
    maybeWorker <- liftIO $ readIORef executionWorkerRef
    case maybeWorker of
      Nothing ->
        void $ element (epStatus editor)
          # set UI.text "No active program to reset."
      Just worker -> do
        liftIO $ sendExecutionCommand worker ResetCommand
        void $ element (epStatus editor)
          # set UI.text "Execution reset to the initial state."

  on UI.click (epCompileButton editor) $ \_ -> do
    source <- get UI.value (epSourceArea editor)
    liftIO $ writeIORef savedSourceRef source

    -- Run the compiler pipeline and measure its execution time.
    (stages, compileTimeMs) <- liftIO $ compileStagesTimed source

    -- Calculate statistics using the already-produced pipeline stages.
    let astNodeCount = case psParse stages of
          Right (program, _) -> Just (countASTNodes program)
          Left _             -> Nothing

        bytecodeCount = case psResult stages of
          CompilationSuccess program ->
            Just (countBytecodeInstructions program)
          _ -> Nothing

        stats = CompilationStats
          { statLogicalLines  = countLogicalLines source
          , statTokenCount    = countTokens (psTokens stages)
          , statASTNodes      = astNodeCount
          , statBytecodeCount = bytecodeCount
          , statCompileTimeMs = compileTimeMs
          }

    updateCompilationStatsPanel compilationStatsPanel stats

    -- Stage indicator + located, explained errors for this compile.
    updateErrorPanel errorPanel (buildReport (outcomeOf source stages))

    updateTokenViewer tokenViewer (psTokens stages) (epSourceArea editor)

    case psParse stages of
      Right (program, _leftoverTokens) ->
        updateASTViewer astViewer (Right program)
      Left parseErr ->
        updateASTViewer astViewer (Left $ "Parse failed: " ++ show parseErr)

    -- Build the Source -> Token -> AST link table from the same stages
    -- (empty AST column if parsing failed) and refresh the Pipeline Link panel.
    let compiledInstrs = case psResult stages of
          CompilationSuccess cp -> Just (cpInstrs cp)
          _                     -> Nothing
        linkTable = case psParse stages of
          Right (program, _) -> buildLinkTable source (psTokens stages) program compiledInstrs
          Left _             -> buildLinkTable source (psTokens stages) [] Nothing
    updateLinkPanel linkPanel linkTable

    -- State machines extracted from the AST (empty if parsing failed).
    let machines = case psParse stages of
          Right (program, _) -> extractMachines program
          Left _             -> []

    case psResult stages of
      CompilationSuccess compiledProgram -> do
        void $ element (epStatus editor)
          # set UI.text "Compiled successfully. Execution is paused."

        updateBytecodeViewer bytecodeViewer
          (formatCompiledProgram compiledProgram)

        liftIO $ atomicWriteIORef traceQueueRef []
        liftIO $ atomicWriteIORef compiledProgramRef (Just compiledProgram)

        liftIO $ writeIORef machinesRef machines
        liftIO $ writeIORef graphMemRef Map.empty

        let initialVarEnv = Map.empty
            instrs = cpInstrs compiledProgram
            endPC = length instrs

        -- Run the main (top-level) body once so `let`/`const` values
        -- exist when a key event later runs a handler.
        mainVars <- liftIO $ safeRunMain compiledProgram

        let initialSimState =
              initSimState simWidth simHeight mainVars

        liftIO $ writeIORef simStateRef initialSimState
        liftIO $ writeIORef savedVarEnvRef initialVarEnv
        liftIO $ enqueueTraceUpdate traceQueueRef (SimUpdate initialSimState)

        -- Initialize a fresh VM controller at instruction pointer 0.
        let initialController =
              initStepController instrs initialVarEnv 0 () endPC

        -- Clear the previous execution worker.
        liftIO $ writeIORef executionWorkerRef Nothing

        -- Show the initial VM state.
        let initialVMState = controllerVMState initialController

        updateStackTraceViewer stackTraceViewer
          [ "IP: " ++ show (vmPC initialVMState)
          , ""
          , "Operand Stack"
          , "-------------"
          ]

        -- Start a worker that executes one instruction at a time.
        worker <- liftIO $
          createExecutionWorker
            defaultHostEnv
            initialController
            (\snapshot ->
              enqueueTraceUpdate traceQueueRef
                (LiveFrame
                  (initialVMState
                    { vmPC = snapshotIP snapshot
                    , vmStack = snapshotStack snapshot
                    , vmVars = snapshotVars snapshot
                  })
                )
            )

        liftIO $ writeIORef executionWorkerRef (Just worker)

        -- Show the first instruction in the pipeline view.
        selectInLinkPanel linkPanel (SelCode (vmPC initialVMState))

      SemanticErrors errs -> do
        void $ element (epStatus editor) # set UI.text
          ("Semantic errors:\n" ++ unlines (map show errs))
        void $ element graphBody # set UI.html
          "<i>(compile failed -- no state machine)</i>"
        updateBytecodeViewer bytecodeViewer
          ["(compile failed -- no bytecode)"]
        updateStackTraceViewer stackTraceViewer
          ["(compile failed -- nothing to run)"]

      ParseError err -> do
        void $ element (epStatus editor) # set UI.text
          ("Parse error: " ++ err)
        void $ element graphBody # set UI.html
          "<i>(compile failed -- no state machine)</i>"
        updateBytecodeViewer bytecodeViewer
          ["(compile failed -- no bytecode)"]
        updateStackTraceViewer stackTraceViewer
          ["(compile failed -- nothing to run)"]

-- | Actually run every event handler registered in the compiled
-- program once, in the order Bytecode.Generator recorded them,
-- against a fresh simulation world.
runAllHandlers :: CompiledProgram -> VarEnv -> (TraceUpdate -> IO ()) -> IO [String]
runAllHandlers prog initialVarEnv sendTrace = do
  ref <- newIORef (initSimState simWidth simHeight initialVarEnv)
  let specs = map fst (cpHandlers prog)
      trace = sendTrace . LiveFrame

  -- Send initial state before any handlers run
  initialSimState <- readIORef ref
  sendTrace (SimUpdate initialSimState)

  mapM_ (\spec -> do
    stepEventWithTrace ref prog spec trace
    currentSimState <- readIORef ref
    sendTrace (SimUpdate currentSimState)
    ) specs

  finalState <- readIORef ref
  pure $
    [ "Ran " ++ show (length specs) ++ " event handler(s): " ++ show specs
    , ""
    , "Final vars: " ++ show (Map.toList (simVars finalState))
    , ""
    , "Execution trace (oldest first):"
    ] ++ reverse (simLog finalState)

runMain :: CompiledProgram -> VarEnv -> (VMState -> IO ()) -> IO VarEnv
runMain prog varEnv trace = do
  let st0 = initVMState (cpInstrs prog) varEnv 0
  (stFinal, ()) <- execLoopWithTrace defaultHostEnv (handlerEnd "" (cpInstrs prog) []) () trace st0
  pure (vmVars stFinal)

-- | What the error panel needs from one 'compileStages' run.
outcomeOf :: String -> PipelineStages -> PipelineOutcome
outcomeOf source stages = PipelineOutcome
  { poSource         = source
  , poTokens         = psTokens stages
  , poParseError     = either (Just . show) (const Nothing) (psParse stages)
  , poSemanticErrors = case psResult stages of
                         SemanticErrors es -> map show es
                         _                 -> []
  , poCompiled       = case psResult stages of
                         CompilationSuccess _ -> True
                         _                    -> False
  }

-- | 'runMain' that can never take the page down: if the VM throws while
-- running the top-level code, start the simulation with no variables.
safeRunMain :: CompiledProgram -> IO VarEnv
safeRunMain prog = do
  r <- try (runMain prog Map.empty (\_ -> pure ()))
  pure (either (\e -> const Map.empty (e :: SomeException)) id r)

enqueueTraceUpdate :: IORef [TraceUpdate] -> TraceUpdate -> IO ()
enqueueTraceUpdate ref update = atomicModifyIORef' ref (\updates -> (updates ++ [update], ()))

popTraceUpdate :: [TraceUpdate] -> ([TraceUpdate], Maybe TraceUpdate)
popTraceUpdate [] = ([], Nothing)
popTraceUpdate (update:updates) = (updates, Just update)

browserKeyName :: Int -> Maybe String
browserKeyName keyCode
  | keyCode >= 65 && keyCode <= 90 = Just [chr keyCode]
  | keyCode >= 48 && keyCode <= 57 = Just [chr keyCode]
  | keyCode >= 112 && keyCode <= 123 = Just ("F" ++ show (keyCode - 111))
  | otherwise = lookup keyCode
      [ (8, "BACKSPACE")
      , (9, "TAB")
      , (13, "ENTER")
      , (16, "SHIFT")
      , (17, "CTRL")
      , (18, "ALT")
      , (27, "ESCAPE")
      , (32, "SPACE")
      , (33, "PAGE_UP")
      , (34, "PAGE_DOWN")
      , (35, "END")
      , (36, "HOME")
      , (37, "LEFT")
      , (38, "UP")
      , (39, "RIGHT")
      , (40, "DOWN")
      , (46, "DELETE")
      ]

matchingKeyName :: CompiledProgram -> String -> Maybe String
matchingKeyName prog keyName =
  case find matches (map fst (cpHandlers prog)) of
    Just (KeyPress actualName) -> Just actualName
    _                          -> Nothing
  where
    matches (KeyPress actualName) = normalize actualName == normalize keyName
    matches _                    = False
    normalize = map toUpper

setActiveView :: Element -> Bool -> UI ()
setActiveView button active =
  void $ element button # set UI.style
    [ ("background", if active then "#2e5d50" else "transparent")
    , ("color", if active then "#fff" else "inherit")
    , ("border", "1px solid #2e5d50")
    , ("border-radius", "4px")
    , ("cursor", "pointer")
    , ("padding", "6px 10px")
    ]

------------------------------------------------------------------------
-- State machine view helpers

-- | Track the current value of a state variable and the last transition
-- (old, new) so the graph can highlight the arrow that was just taken.
advance :: Maybe (Int, Maybe (Int, Int)) -> Int -> (Int, Maybe (Int, Int))
advance Nothing n = (n, Nothing)
advance (Just (old, lastE)) n
  | n == old  = (old, lastE)
  | otherwise = (n, Just (old, n))

refreshStateGraph :: Element -> IORef GraphMemory -> [StateMachine] -> VarEnv -> UI ()
refreshStateGraph body memRef machines vars = do
  mem <- liftIO (readIORef memRef)
  let curOf m = case Map.lookup (smVar m) vars of
                  Just (VInt n) -> Just n
                  _             -> Nothing
      mem' = Map.fromList
        [ (smVar m, advance (Map.lookup (smVar m) mem) n)
        | m <- machines, Just n <- [curOf m] ]
      views = [ ( m
                , fst <$> Map.lookup (smVar m) mem'
                , Map.lookup (smVar m) mem' >>= snd )
              | m <- machines ]
  liftIO (writeIORef memRef mem')
  void $ element body # set UI.html (machinesHtml views)