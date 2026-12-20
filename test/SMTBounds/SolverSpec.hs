module SMTBounds.SolverSpec (spec) where

import Test.Hspec
import qualified SimpleSMT as SMT
import Analysis.SMTBounds.Solver
import Analysis.SMTBounds.VCGen (VC(..))

import Utils.Annotations (Location(Internal))
import Elaboration.Obligations (CheckKind(IndexInBounds))

-- Configuración por defecto para arrancar Z3
defaultConfig :: SolverConfig
defaultConfig = SolverConfig
  { solverExe     = "z3"
  , solverArgs    = ["-in"]
  , solverTimeout = Just 1000
  }

spec :: Spec
spec = describe "SMTBounds.Solver" $ do

  it "devuelve Proved cuando el índice está garantizado en rango (x = 2 < 10)" $ do
    
    -- Construimos una VC válida manualmente:
    -- Simbolo: x : BitVec 32
    -- Definición SSA: x = 2
    -- Goal (Propiedad): x < 10 (usando bvult: BitVector Unsigned Less Than)
    let vcValid = VC
          { vcObligationId   = (Internal, IndexInBounds)
          , vcVars           = [("x", SMT.tBits 32)]
          , vcDefinitions    = [SMT.eq (SMT.Atom "x") (SMT.bvBin 32 2)]
          , vcPathConditions = []
          , vcGoal           = SMT.bvULt (SMT.Atom "x") (SMT.bvBin 32 10)
          }

    (res, _) <- checkVC defaultConfig vcValid
    res `shouldBe` Safe

  it "devuelve NotProved cuando el índice sale de rango (x = 15 >= 10)" $ do

    -- Construimos una VC inválida manualmente:
    -- x = 15, Goal: x < 10
    let vcInvalid = VC
          { vcObligationId   = (Internal, IndexInBounds)
          , vcVars           = [("x", SMT.tBits 32)]
          , vcDefinitions    = [SMT.eq (SMT.Atom "x") (SMT.bvBin 32 15)]
          , vcPathConditions = []
          , vcGoal           = SMT.bvULt (SMT.Atom "x") (SMT.bvBin 32 10)
          }

    (res, _) <- checkVC defaultConfig vcInvalid
    case res of
      Unsafe _ -> return () -- Correcto: Z3 detectó que la propiedad no se cumple
      _ -> expectationFailure ("Se esperaba NotProved pero se obtuvo: " ++ show res)
    