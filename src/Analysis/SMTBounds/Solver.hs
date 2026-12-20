-- | The Z3 process and the queries of the verification conditions.
module Analysis.SMTBounds.Solver where

import qualified SimpleSMT as SMT
import qualified Analysis.SMTBounds.VCGen as VCGen
import SimpleSMT (SExpr)
import Data.IORef

data SolverConfig = SolverConfig {
    solverExe :: FilePath,
    solverArgs :: [String],
    solverTimeout :: Maybe Int
}

data VCResult
  = Safe
  | Unsafe (Maybe [(SMT.SExpr, SMT.Value)])
  | Unknown
  deriving (Show, Eq)

data RawTrace = RawTrace
  { trSent     :: String
  , trReceived :: String
  } deriving (Show)

newtype Solver = Solver {unSolver :: SMT.Solver}

newSolver :: SolverConfig -> IO Solver
newSolver config =
    do
        let file = solverExe config
        let args = solverArgs config
        let timeout = solverTimeout config
        s <- SMT.newSolver file args Nothing
        return (Solver s)

closeSolver :: Solver -> IO ()
closeSolver s = 
    do
        _ <- SMT.stop (unSolver s)
        return ()

checkVC :: SolverConfig -> VCGen.VC -> IO (VCResult, RawTrace)
checkVC config vc = do
    
    ioRef <- newIORef []

    --Creación del solver y declaración de la lógica
    let file = solverExe config
    let args = solverArgs config
    let timeout = solverTimeout config
    mysolver <- SMT.newSolver file args Nothing

    SMT.setLogic mysolver "QF_BV"

    --Declaración de variables libres
    mapM_ (\(name, typ) -> SMT.declare mysolver name typ) (VCGen.vcVars vc)

    mapM_ (SMT.assert mysolver) (VCGen.vcDefinitions vc)
    mapM_ (SMT.assert mysolver) (VCGen.vcPathConditions vc)

    --Condición a verificar (acceso al array)
    SMT.assert mysolver (SMT.not (VCGen.vcGoal vc))

    result <- SMT.check mysolver
    vcResult <- case result of
        SMT.Unsat   -> return Safe
        SMT.Unknown -> return Unknown
        SMT.Sat -> do
            let varExprs = map (SMT.Atom . fst) (VCGen.vcVars vc)
            counterexample <- SMT.getExprs mysolver varExprs
            return (Unsafe (Just counterexample))
    
    closeSolver (Solver mysolver)
    return (vcResult, RawTrace { trSent = "", trReceived = "" })
