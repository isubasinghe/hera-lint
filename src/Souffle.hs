{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Souffle
    ( HeraLint(..)
    , StepFact(..)
    , StepInputFact(..)
    , StepOutputFact(..)
    , FlowFact(..)
    , ErrorFact(..)
    , WarningFact(..)
    , runAnalysis
    ) where

import GHC.Generics (Generic)
import Data.Int (Int32)
import Control.Exception (catch, SomeException)
import qualified Language.Souffle.Interpreted as Souffle

-- | The Souffle program handle
data HeraLint = HeraLint

-- | step(id, name, context) - A workflow step
-- context: 0 = Normal, 1 = InConditional, 2 = InLoop, 3 = InWith
data StepFact = StepFact Int32 String Int32
  deriving stock (Eq, Show, Generic)

-- | step_input(step_id, param_name) - Step consumes this parameter
data StepInputFact = StepInputFact Int32 String
  deriving stock (Eq, Show, Generic)

-- | step_output(step_id, param_name) - Step produces this parameter
data StepOutputFact = StepOutputFact Int32 String
  deriving stock (Eq, Show, Generic)

-- | flow(from_id, to_id) - Control flow edge
data FlowFact = FlowFact Int32 Int32
  deriving stock (Eq, Show, Generic)

-- | error(step_id, step_name, param_name) - Undefined parameter error
data ErrorFact = ErrorFact Int32 String String
  deriving stock (Eq, Show, Generic)

-- | warning(step_id, step_name, param_name) - Potentially undefined parameter warning
data WarningFact = WarningFact Int32 String String
  deriving stock (Eq, Show, Generic)

-- Marshal instances (automatic derivation via Generic)
instance Souffle.Marshal StepFact
instance Souffle.Marshal StepInputFact
instance Souffle.Marshal StepOutputFact
instance Souffle.Marshal FlowFact
instance Souffle.Marshal ErrorFact
instance Souffle.Marshal WarningFact

-- Fact instances
instance Souffle.Fact StepFact where
  type FactDirection StepFact = 'Souffle.Input
  factName _ = "step"

instance Souffle.Fact StepInputFact where
  type FactDirection StepInputFact = 'Souffle.Input
  factName _ = "step_input"

instance Souffle.Fact StepOutputFact where
  type FactDirection StepOutputFact = 'Souffle.Input
  factName _ = "step_output"

instance Souffle.Fact FlowFact where
  type FactDirection FlowFact = 'Souffle.Input
  factName _ = "flow"

instance Souffle.Fact ErrorFact where
  type FactDirection ErrorFact = 'Souffle.Output
  factName _ = "error"

instance Souffle.Fact WarningFact where
  type FactDirection WarningFact = 'Souffle.Output
  factName _ = "warning"

-- Program instance
instance Souffle.Program HeraLint where
  type ProgramFacts HeraLint = 
    '[StepFact, StepInputFact, StepOutputFact, FlowFact, ErrorFact, WarningFact]
  programName _ = "hera_lint"

-- | Ensure there is at least a dummy fact if the list is empty
-- This forces the creation of the fact file
ensureStepFacts :: [StepFact] -> [StepFact]
ensureStepFacts [] = [StepFact (-1) "__dummy__" (-1)]  -- Will be filtered by rules
ensureStepFacts xs = xs

ensureInputFacts :: [StepInputFact] -> [StepInputFact]
ensureInputFacts [] = [StepInputFact (-1) "__dummy__"]
ensureInputFacts xs = xs

ensureOutputFacts :: [StepOutputFact] -> [StepOutputFact]
ensureOutputFacts [] = [StepOutputFact (-1) "__dummy__"]
ensureOutputFacts xs = xs

ensureFlowFacts :: [FlowFact] -> [FlowFact]
ensureFlowFacts [] = [FlowFact (-1) (-1)]
ensureFlowFacts xs = xs

-- | Run the Souffle analysis and return errors and warnings
runAnalysis :: [StepFact] -> [StepInputFact] -> [StepOutputFact] -> [FlowFact] 
            -> IO (Maybe ([ErrorFact], [WarningFact]))
runAnalysis steps inputs outputs flows = do
  -- Configure Souffle to find our datalog file
  cfg <- Souffle.defaultConfig
  let cfg' = cfg { Souffle.cfgDatalogDir = "datalog" }
  
  result <- catch (runSouffleAnalysis cfg' steps inputs outputs flows) handleError
  return result
  where
    handleError :: SomeException -> IO (Maybe ([ErrorFact], [WarningFact]))
    handleError e = do
      putStrLn $ "Souffle error: " ++ show e
      return Nothing

runSouffleAnalysis :: Souffle.Config -> [StepFact] -> [StepInputFact] -> [StepOutputFact] -> [FlowFact]
                   -> IO (Maybe ([ErrorFact], [WarningFact]))
runSouffleAnalysis cfg steps inputs outputs flows = do
  Souffle.runSouffleWith cfg HeraLint $ \maybeHandle -> do
    case maybeHandle of
      Nothing -> return Nothing
      Just handle -> do
        -- Add input facts (ensuring files are created even if empty)
        Souffle.addFacts handle (ensureStepFacts steps)
        Souffle.addFacts handle (ensureInputFacts inputs)
        Souffle.addFacts handle (ensureOutputFacts outputs)
        Souffle.addFacts handle (ensureFlowFacts flows)
        
        -- Run the analysis
        Souffle.run handle
        
        -- Get results (filter out dummy results if any)
        errors <- Souffle.getFacts handle
        warnings <- Souffle.getFacts handle
        
        let filteredErrors = filter (\(ErrorFact sid _ _) -> sid >= 0) errors
        let filteredWarnings = filter (\(WarningFact sid _ _) -> sid >= 0) warnings
        
        return $ Just (filteredErrors, filteredWarnings)
