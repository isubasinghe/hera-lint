{-# LANGUAGE DeriveGeneric #-}

module Lib
    ( processFile
    , Step(..)
    , StepContext(..)
    , HeraGraph
    ) where

import Language.Python.Version3
import qualified Language.Python.Common.AST as AST
import Data.Graph.Inductive
import Data.Maybe (mapMaybe, maybeToList, fromMaybe)
import Data.List (nub)
import Data.Int (Int32)
import GHC.Generics (Generic)

import qualified Souffle as S

-- | Context of a step - determines if we emit error or warning
data StepContext 
  = Normal        -- ^ Sequential flow - errors for undefined params
  | InConditional -- ^ Inside if/else - warnings for undefined params
  | InLoop        -- ^ Inside loop - warnings for undefined params
  | InWith        -- ^ Inside with block (DAG, Workflow)
  deriving (Show, Eq, Generic)

-- | Convert StepContext to Souffle encoding
contextToInt :: StepContext -> Int32
contextToInt Normal = 0
contextToInt InConditional = 1
contextToInt InLoop = 2
contextToInt InWith = 3

-- | Whether this is a template or an actual task
data StepKind
  = TemplateStep      -- ^ Container, template definition (not executed)
  | TaskStep          -- ^ Task that executes a template
  | ScriptStep        -- ^ @script decorated function call
  deriving (Show, Eq, Generic)

-- | A step/task in the Hera workflow
data Step = Step
  { stepId :: Int              -- ^ Unique identifier
  , stepVariableName :: String -- ^ Variable name (e.g., "t1", "fc")
  , stepName :: String         -- ^ User-defined name from name= argument
  , stepKind :: StepKind       -- ^ Template or Task
  , stepTemplate :: Maybe String -- ^ For Tasks: which template variable they use
  , inputParams :: [String]    -- ^ Parameters consumed by this step
  , outputParams :: [String]   -- ^ Parameters produced by this step
  , paramPassing :: [(String, String, String)] -- ^ (fromVar, fromParam, toParam) for arguments
  , dependencies :: [String]   -- ^ Variable names this depends on
  , stepContext :: StepContext -- ^ Context for error/warning determination
  } deriving (Show, Eq, Generic)

-- | Edge type for parameter passing analysis
data EdgeType = 
    FlowEdge              -- ^ Simple control flow (>>)
  | ParamEdge String String -- ^ Parameter passing (from param, to param)
  deriving (Show, Eq)

type HeraGraph = Gr Step EdgeType

-- | Extract the name from a Parameter constructor call
extractParameterName :: AST.ExprSpan -> Maybe String
extractParameterName expr = case expr of
  AST.Call (AST.Var (AST.Ident "Parameter" _) _) args _ ->
    getNameFromArgs args
  _ -> Nothing
  where
    getNameFromArgs [] = Nothing
    getNameFromArgs (arg:args') = case arg of
      AST.ArgKeyword (AST.Ident "name" _) (AST.Strings [s] _) _ -> Just (read s)
      _ -> getNameFromArgs args'

-- | Extract parameter names from outputs= argument
extractOutputParams :: [AST.ArgumentSpan] -> [String]
extractOutputParams [] = []
extractOutputParams (arg:args) = case arg of
  AST.ArgKeyword (AST.Ident "outputs" _) expr _ ->
    extractParamsFromExpr expr ++ extractOutputParams args
  _ -> extractOutputParams args
  where
    extractParamsFromExpr e = case e of
      AST.Call _ _ _ -> maybeToList (extractParameterName e)
      AST.List elems _ -> mapMaybe extractParameterName elems
      _ -> []

-- | Extract parameter names from inputs= argument  
extractInputParams :: [AST.ArgumentSpan] -> [String]
extractInputParams [] = []
extractInputParams (arg:args) = case arg of
  AST.ArgKeyword (AST.Ident "inputs" _) expr _ ->
    extractParamsFromExpr expr ++ extractInputParams args
  _ -> extractInputParams args
  where
    extractParamsFromExpr e = case e of
      AST.Call _ _ _ -> maybeToList (extractParameterName e)
      AST.List elems _ -> mapMaybe extractParameterName elems
      _ -> []

-- | Extract the name= argument value
extractStepName :: [AST.ArgumentSpan] -> String
extractStepName [] = ""
extractStepName (arg:args) = case arg of
  AST.ArgKeyword (AST.Ident "name" _) (AST.Strings [s] _) _ -> read s
  _ -> extractStepName args

-- | Extract the template= argument variable name
extractTemplateVar :: [AST.ArgumentSpan] -> Maybe String
extractTemplateVar [] = Nothing
extractTemplateVar (arg:args) = case arg of
  AST.ArgKeyword (AST.Ident "template" _) (AST.Var (AST.Ident name _) _) _ -> Just name
  _ -> extractTemplateVar args

-- | Extract parameter passing from arguments= argument
-- arguments=t1.get_parameter("x").with_name("a") -> [("t1", "x", "a")]
extractParamPassing :: [AST.ArgumentSpan] -> [(String, String, String)]
extractParamPassing [] = []
extractParamPassing (arg:args) = case arg of
  AST.ArgKeyword (AST.Ident "arguments" _) expr _ ->
    extractGetParameterWithName expr ++ extractParamPassing args
  _ -> extractParamPassing args

-- | Extract t.get_parameter("x").with_name("y") patterns
-- Returns (varName, fromParam, toParam)
extractGetParameterWithName :: AST.ExprSpan -> [(String, String, String)]
extractGetParameterWithName expr = case expr of
  -- Match: something.with_name("y") where something is get_parameter
  AST.Call (AST.Dot baseExpr (AST.Ident "with_name" _) _) args _ ->
    case getFirstStringArg args of
      Just toParam ->
        case extractGetParameterBase baseExpr of
          Just (varName, fromParam) -> [(varName, fromParam, toParam)]
          Nothing -> []
      Nothing -> extractGetParameterWithName baseExpr
  -- Match: something.get_parameter("x") without with_name - param name unchanged
  AST.Call (AST.Dot baseExpr (AST.Ident "get_parameter" _) _) args _ ->
    case (getVarName baseExpr, getFirstStringArg args) of
      (Just varName, Just paramName) -> [(varName, paramName, paramName)]
      _ -> []
  -- Recurse into other expressions
  AST.BinaryOp _ left right _ -> 
    extractGetParameterWithName left ++ extractGetParameterWithName right
  AST.Call func argList _ -> 
    extractGetParameterWithName func ++ concatMap extractFromArg argList
  AST.Dot base _ _ -> extractGetParameterWithName base
  AST.List elems _ -> concatMap extractGetParameterWithName elems
  _ -> []
  where
    extractFromArg (AST.ArgExpr e _) = extractGetParameterWithName e
    extractFromArg (AST.ArgKeyword _ e _) = extractGetParameterWithName e
    extractFromArg _ = []

-- | Extract base get_parameter call: varName.get_parameter("param") -> (varName, param)
extractGetParameterBase :: AST.ExprSpan -> Maybe (String, String)
extractGetParameterBase expr = case expr of
  AST.Call (AST.Dot baseExpr (AST.Ident "get_parameter" _) _) args _ ->
    case (getVarName baseExpr, getFirstStringArg args) of
      (Just varName, Just paramName) -> Just (varName, paramName)
      _ -> Nothing
  AST.Call base _ _ -> extractGetParameterBase base
  _ -> Nothing

-- | Extract dependency refs from arguments (just the variable names)
extractArgumentRefs :: [AST.ArgumentSpan] -> [(String, String)]
extractArgumentRefs [] = []
extractArgumentRefs (arg:args) = case arg of
  AST.ArgKeyword (AST.Ident "arguments" _) expr _ ->
    extractGetParameterCalls expr ++ extractArgumentRefs args
  _ -> extractArgumentRefs args

-- | Find all t.get_parameter("x") calls
extractGetParameterCalls :: AST.ExprSpan -> [(String, String)]
extractGetParameterCalls expr = case expr of
  AST.Call (AST.Dot baseExpr (AST.Ident "get_parameter" _) _) args _ ->
    case (getVarName baseExpr, getFirstStringArg args) of
      (Just varName, Just paramName) -> [(varName, paramName)]
      _ -> []
  AST.Call (AST.Dot baseExpr (AST.Ident "with_name" _) _) _ _ ->
    extractGetParameterCalls baseExpr
  AST.BinaryOp _ left right _ -> 
    extractGetParameterCalls left ++ extractGetParameterCalls right
  AST.Call func argList _ -> 
    extractGetParameterCalls func ++ concatMap extractFromArg argList
  AST.Dot base _ _ -> extractGetParameterCalls base
  AST.List elems _ -> concatMap extractGetParameterCalls elems
  _ -> []
  where
    extractFromArg (AST.ArgExpr e _) = extractGetParameterCalls e
    extractFromArg (AST.ArgKeyword _ e _) = extractGetParameterCalls e
    extractFromArg _ = []

-- | Get the first string argument from a list of arguments
getFirstStringArg :: [AST.ArgumentSpan] -> Maybe String
getFirstStringArg [] = Nothing
getFirstStringArg (arg:args') = case arg of
  AST.ArgExpr (AST.Strings [s] _) _ -> Just (read s)
  _ -> getFirstStringArg args'

-- | Get variable name from an expression
getVarName :: AST.ExprSpan -> Maybe String
getVarName (AST.Var (AST.Ident name _) _) = Just name
getVarName _ = Nothing

-- | Extract dependencies from >> operator
extractFlowDependencies :: AST.ExprSpan -> [(String, String)]
extractFlowDependencies expr = case expr of
  AST.BinaryOp (AST.ShiftRight _) left right _ ->
    case (getVarName left, getVarName right) of
      (Just l, Just r) -> [(l, r)]
      _ -> extractFlowDependencies left ++ extractFlowDependencies right
  AST.BinaryOp _ left right _ ->
    extractFlowDependencies left ++ extractFlowDependencies right
  _ -> []

-- | Extract dependencies from .on_other_result() calls
extractOnOtherResult :: AST.ExprSpan -> [(String, String)]
extractOnOtherResult expr = case expr of
  AST.Call (AST.Dot baseExpr (AST.Ident "on_other_result" _) _) args _ ->
    case getFirstVarArg args of
      Just depVar -> 
        case getVarNameFromChain baseExpr of
          Just thisVar -> [(depVar, thisVar)]
          Nothing -> []
      Nothing -> []
  AST.Call base args _ ->
    extractOnOtherResult base ++ concatMap extractFromArg args
  AST.Dot base _ _ -> extractOnOtherResult base
  _ -> []
  where
    extractFromArg (AST.ArgExpr e _) = extractOnOtherResult e
    extractFromArg (AST.ArgKeyword _ e _) = extractOnOtherResult e
    extractFromArg _ = []

-- | Get variable name from a chain
getVarNameFromChain :: AST.ExprSpan -> Maybe String
getVarNameFromChain (AST.Var (AST.Ident name _) _) = Just name
getVarNameFromChain (AST.Call base _ _) = getVarNameFromChain base
getVarNameFromChain (AST.Dot base _ _) = getVarNameFromChain base
getVarNameFromChain _ = Nothing

-- | Get first variable argument
getFirstVarArg :: [AST.ArgumentSpan] -> Maybe String
getFirstVarArg [] = Nothing
getFirstVarArg (arg:args') = case arg of
  AST.ArgExpr (AST.Var (AST.Ident name _) _) _ -> Just name
  _ -> getFirstVarArg args'

-- | Check if a constructor creates Tasks/Containers
isTemplateConstructor :: String -> Bool
isTemplateConstructor name = name `elem` ["Container", "Step"]

isTaskConstructor :: String -> Bool
isTaskConstructor name = name == "Task"

-- | Convert an assignment statement to a Step
assignmentToStep :: Int -> StepContext -> AST.StatementSpan -> Maybe Step
assignmentToStep idx ctx stmt = case stmt of
  AST.Assign [AST.Var (AST.Ident varName _) _] expr _ ->
    analyzeTaskExpr idx ctx varName expr
  _ -> Nothing

-- | Analyze an expression to extract Task information
analyzeTaskExpr :: Int -> StepContext -> String -> AST.ExprSpan -> Maybe Step
analyzeTaskExpr idx ctx varName expr = case expr of
  -- Task constructor: Task(name="a", template=out, arguments=...)
  AST.Call (AST.Var (AST.Ident funcName _) _) args _ | isTaskConstructor funcName ->
    Just $ Step
      { stepId = idx
      , stepVariableName = varName
      , stepName = extractStepName args
      , stepKind = TaskStep
      , stepTemplate = extractTemplateVar args
      , inputParams = extractInputParams args  -- Direct inputs on Task
      , outputParams = extractOutputParams args  -- Direct outputs on Task
      , paramPassing = extractParamPassing args
      , dependencies = map fst (extractArgumentRefs args)
      , stepContext = ctx
      }
  -- Container/Step template: Container(name="out", inputs=..., outputs=...)
  AST.Call (AST.Var (AST.Ident funcName _) _) args _ | isTemplateConstructor funcName ->
    Just $ Step
      { stepId = idx
      , stepVariableName = varName
      , stepName = extractStepName args
      , stepKind = TemplateStep
      , stepTemplate = Nothing
      , inputParams = extractInputParams args
      , outputParams = extractOutputParams args
      , paramPassing = []
      , dependencies = []
      , stepContext = ctx
      }
  -- Script function call: flip_coin(name="flip-coin")
  AST.Call (AST.Var (AST.Ident funcName _) _) args _ ->
    Just $ Step
      { stepId = idx
      , stepVariableName = varName
      , stepName = extractStepName args
      , stepKind = ScriptStep
      , stepTemplate = Nothing
      , inputParams = []
      , outputParams = []
      , paramPassing = []
      , dependencies = []
      , stepContext = ctx
      }
  -- Chained call: heads(name="heads").on_other_result(fc, "heads")
  AST.Call (AST.Dot baseExpr _ _) _ _ ->
    let baseStep = analyzeTaskExpr idx ctx varName baseExpr
        chainedDeps = extractOnOtherResult expr
    in case baseStep of
      Just s -> Just s { dependencies = dependencies s ++ map fst chainedDeps }
      Nothing -> Nothing
  _ -> Nothing

-- | Process statements and extract steps
processStatements :: Int -> StepContext -> [AST.StatementSpan] -> ([Step], [(String, String)], Int)
processStatements nextId _ [] = ([], [], nextId)
processStatements nextId ctx (stmt:stmts) = 
  case stmt of
    AST.With _ body _ ->
      let 
        (bodySteps, bodyDeps, afterBodyId) = processStatements nextId InWith body
        (restSteps, restDeps, finalId) = processStatements afterBodyId ctx stmts
      in (bodySteps ++ restSteps, bodyDeps ++ restDeps, finalId)
    
    AST.Conditional guards elseBranch _ ->
      let 
        processGuard (_, guardBody) (accSteps, accDeps, accId) =
          let (branchSteps, branchDeps, newId) = processStatements accId InConditional guardBody
          in (accSteps ++ branchSteps, accDeps ++ branchDeps, newId)
        (guardSteps, guardDeps, afterGuardsId) = foldr processGuard ([], [], nextId) guards
        (elseSteps, elseDeps, afterElseId) = processStatements afterGuardsId InConditional elseBranch
        (restSteps, restDeps, finalId) = processStatements afterElseId ctx stmts
      in (guardSteps ++ elseSteps ++ restSteps, guardDeps ++ elseDeps ++ restDeps, finalId)
    
    AST.For _ _ body elseClause _ ->
      let 
        (bodySteps, bodyDeps, afterBodyId) = processStatements nextId InLoop body
        (elseSteps, elseDeps, afterElseId) = processStatements afterBodyId InLoop elseClause
        (restSteps, restDeps, finalId) = processStatements afterElseId ctx stmts
      in (bodySteps ++ elseSteps ++ restSteps, bodyDeps ++ elseDeps ++ restDeps, finalId)
    
    AST.While _ body elseClause _ ->
      let 
        (bodySteps, bodyDeps, afterBodyId) = processStatements nextId InLoop body
        (elseSteps, elseDeps, afterElseId) = processStatements afterBodyId InLoop elseClause
        (restSteps, restDeps, finalId) = processStatements afterElseId ctx stmts
      in (bodySteps ++ elseSteps ++ restSteps, bodyDeps ++ elseDeps ++ restDeps, finalId)
    
    AST.StmtExpr expr _ ->
      let 
        flowDeps = extractFlowDependencies expr
        (restSteps, restDeps, finalId) = processStatements nextId ctx stmts
      in (restSteps, flowDeps ++ restDeps, finalId)
    
    _ -> 
      case assignmentToStep nextId ctx stmt of
        Just step -> 
          let (restSteps, restDeps, finalId) = processStatements (nextId + 1) ctx stmts
          in (step : restSteps, restDeps, finalId)
        Nothing ->
          processStatements nextId ctx stmts

-- | Resolve template references: Tasks inherit inputs/outputs from their templates
resolveTemplates :: [Step] -> [Step]
resolveTemplates steps = map resolve steps
  where
    templateMap = [(stepVariableName s, s) | s <- steps, stepKind s == TemplateStep]
    
    resolve s = case stepKind s of
      TaskStep ->
        case stepTemplate s >>= (`lookup` templateMap) of
          Just tmpl -> s 
            { inputParams = inputParams tmpl ++ inputParams s
            , outputParams = outputParams tmpl ++ outputParams s
            }
          Nothing -> s
      _ -> s

-- | Build a graph from a Python module
buildGraph :: AST.ModuleSpan -> HeraGraph
buildGraph (AST.Module stmts) = 
  let
    (rawSteps, flowDeps, _) = processStatements 0 Normal stmts
    steps = resolveTemplates rawSteps
    varToId = [(stepVariableName s, stepId s) | s <- steps]
    stepNodes = [(stepId s, s) | s <- steps]
    depEdges = concatMap (makeDependencyEdges varToId) steps
    flowEdges = mapMaybe (makeFlowEdge varToId) flowDeps
  in mkGraph stepNodes (nub $ depEdges ++ flowEdges)
  where
    makeDependencyEdges varToId step = 
      mapMaybe (\depVar -> 
        case lookup depVar varToId of
          Just fromId -> Just (fromId, stepId step, FlowEdge)
          Nothing -> Nothing
      ) (dependencies step)
    
    makeFlowEdge varToId (fromVar, toVar) =
      case (lookup fromVar varToId, lookup toVar varToId) of
        (Just fromId, Just toId) -> Just (fromId, toId, FlowEdge)
        _ -> Nothing

-- | Convert graph to Souffle facts, accounting for parameter passing
graphToFacts :: HeraGraph -> ([S.StepFact], [S.StepInputFact], [S.StepOutputFact], [S.FlowFact])
graphToFacts graph = 
  let 
    allNodes = labNodes graph
    allEdges = labEdges graph
    
    -- Only analyze executable steps (Tasks and Scripts), not templates
    executableNodes = filter (\(_, s) -> stepKind s /= TemplateStep) allNodes
    
    -- Build var->step map for parameter passing resolution
    varToStep = [(stepVariableName s, s) | (_, s) <- allNodes]
    
    stepFacts = map makeStepFact executableNodes
    
    -- For each Task, calculate actual inputs needed (inputs - satisfied by arguments)
    inputFacts = concatMap (makeInputFacts varToStep) executableNodes
    
    -- For each Task, inherit outputs from template
    outputFacts = concatMap makeOutputFacts executableNodes
    
    -- Flow between executable steps only
    flowFacts = mapMaybe (makeFlowFact executableNodes) allEdges
  in (stepFacts, inputFacts, outputFacts, flowFacts)
  where
    makeStepFact (_, step) = 
      let displayName = if null (stepName step) then stepVariableName step else stepName step
      in S.StepFact (fromIntegral $ stepId step) displayName (contextToInt $ stepContext step)
    
    -- Calculate inputs: template inputs minus those satisfied by param passing
    makeInputFacts varToStep (_, step) =
      let 
        -- Get all input params this step needs
        allInputs = inputParams step
        -- Get params satisfied by arguments (the "toParam" in param passing)
        satisfiedParams = [toP | (_, _, toP) <- paramPassing step]
        -- Params that still need to be satisfied
        unsatisfiedInputs = filter (`notElem` satisfiedParams) allInputs
      in [S.StepInputFact (fromIntegral $ stepId step) p | p <- unsatisfiedInputs]
    
    makeOutputFacts (_, step) =
      [S.StepOutputFact (fromIntegral $ stepId step) p | p <- outputParams step]
    
    -- Only create flow edges between executable steps
    makeFlowFact execNodes (from, to, _) =
      let execIds = map (stepId . snd) execNodes
      in if from `elem` execIds && to `elem` execIds
         then Just $ S.FlowFact (fromIntegral from) (fromIntegral to)
         else Nothing

-- | Process a Python file and output the analysis
processFile :: FilePath -> IO ()
processFile filePath = do
  putStrLn $ "Reading file: " ++ filePath
  fileContent <- readFile filePath
  case parseModule fileContent filePath of
    Left err -> do
      putStrLn "Parse error:"
      print err
    Right (ast, _comments) -> do
      putStrLn "Successfully parsed Python file.\n"
      let graph = buildGraph ast
      
      putStrLn "=== Extracted Steps ==="
      mapM_ printStep (labNodes graph)
      
      putStrLn "\n=== Dependencies (Edges) ==="
      mapM_ printEdge (labEdges graph)
      
      putStrLn "\n=== Running Souffle Analysis ==="
      let (stepFacts, inputFacts, outputFacts, flowFacts) = graphToFacts graph
      
      putStrLn $ "  Executable Steps: " ++ show (length stepFacts)
      putStrLn $ "  Unsatisfied Inputs: " ++ show (length inputFacts)
      putStrLn $ "  Outputs: " ++ show (length outputFacts)
      putStrLn $ "  Flow edges: " ++ show (length flowFacts)
      
      -- Debug: show what we're passing to Souffle
      when (not $ null inputFacts) $ do
        putStrLn "  Input facts:"
        mapM_ (\(S.StepInputFact sid p) -> putStrLn $ "    Step " ++ show sid ++ " needs: " ++ p) inputFacts
      
      result <- S.runAnalysis stepFacts inputFacts outputFacts flowFacts
      case result of
        Nothing -> do
          putStrLn "\nFailed to initialize Souffle. Falling back to simple analysis.\n"
          putStrLn "=== Simple Analysis Results ==="
          simpleAnalysis graph
        Just (errors, warnings) -> do
          putStrLn "\n=== Analysis Results ==="
          if null errors && null warnings
            then putStrLn "No issues found!"
            else do
              mapM_ printError errors
              mapM_ printWarning warnings
  where
    when True action = action
    when False _ = return ()

-- | Print a step
printStep :: (Int, Step) -> IO ()
printStep (_, step) = do
  let displayName = if null (stepName step) 
                    then stepVariableName step 
                    else stepName step
  putStrLn $ "Step " ++ show (stepId step) ++ ": " ++ displayName ++ 
             " (var: " ++ stepVariableName step ++ ", kind: " ++ show (stepKind step) ++ ")"
  putStrLn $ "  Template:      " ++ fromMaybe "none" (stepTemplate step)
  putStrLn $ "  Inputs:        " ++ show (inputParams step)
  putStrLn $ "  Outputs:       " ++ show (outputParams step)
  putStrLn $ "  ParamPassing:  " ++ show (paramPassing step)
  putStrLn $ "  Dependencies:  " ++ show (dependencies step)
  putStrLn $ "  Context:       " ++ show (stepContext step)

-- | Print an edge
printEdge :: (Int, Int, EdgeType) -> IO ()
printEdge (from, to, edgeType) = 
  putStrLn $ "  " ++ show from ++ " -> " ++ show to ++ " [" ++ show edgeType ++ "]"

-- | Print an error from Souffle
printError :: S.ErrorFact -> IO ()
printError (S.ErrorFact stepId' stepName' paramName) =
  putStrLn $ "ERROR [Step " ++ show stepId' ++ " '" ++ stepName' ++ 
             "']: Uses undefined parameter '" ++ paramName ++ "'"

-- | Print a warning from Souffle
printWarning :: S.WarningFact -> IO ()
printWarning (S.WarningFact stepId' stepName' paramName) =
  putStrLn $ "WARNING [Step " ++ show stepId' ++ " '" ++ stepName' ++ 
             "']: Uses potentially undefined parameter '" ++ paramName ++ "' (in loop/conditional)"

-- | Fallback simple analysis without Souffle
simpleAnalysis :: HeraGraph -> IO ()
simpleAnalysis graph = do
  let steps = [s | (_, s) <- labNodes graph, stepKind s /= TemplateStep]
  analyze [] steps
  where
    analyze :: [String] -> [Step] -> IO ()
    analyze _ [] = putStrLn "Analysis complete."
    analyze available (step:rest) = do
      let satisfiedParams = [toP | (_, _, toP) <- paramPassing step]
      let unsatisfiedInputs = filter (`notElem` satisfiedParams) (inputParams step)
      let missingInputs = filter (`notElem` available) unsatisfiedInputs
      
      if null missingInputs
        then return ()
        else do
          let displayName = if null (stepName step) 
                            then stepVariableName step 
                            else stepName step
          case stepContext step of
            Normal -> 
              putStrLn $ "ERROR: Step '" ++ displayName ++ 
                         "' uses undefined parameters: " ++ show missingInputs
            InWith -> 
              putStrLn $ "ERROR: Step '" ++ displayName ++ 
                         "' (in DAG/Workflow) uses undefined parameters: " ++ show missingInputs
            InConditional ->
              putStrLn $ "WARNING: Step '" ++ displayName ++ 
                         "' (in conditional) uses potentially undefined parameters: " ++ show missingInputs
            InLoop ->
              putStrLn $ "WARNING: Step '" ++ displayName ++ 
                         "' (in loop) uses potentially undefined parameters: " ++ show missingInputs
      
      let newAvailable = available ++ outputParams step
      analyze newAvailable rest
