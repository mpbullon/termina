{-# OPTIONS_GHC -Wno-unused-top-binds #-}
-- | The walk of a body that gives a verification condition for each obligation.
module Analysis.SMTBounds.VCGen where

import qualified SimpleSMT as SMT
import Elaboration.Obligations (ObligationId)
import Semantic.AST as AST
import qualified Data.Map as Map
import Data.List (nub)

data VC = VC
  { vcObligationId      :: ObligationId         -- qué obligación se está intentando verificar
  , vcVars  :: [(String, SMT.SExpr)]  -- todas las variables creadas hasta ese punto del programa, con su tipo
  , vcDefinitions  :: [SMT.SExpr]     -- asignaciones (no se desapila)
  , vcPathConditions :: [SMT.SExpr]   -- hipótesis activas (se desapila)
  , vcGoal      :: SMT.SExpr          -- lo que queremos probar (bvult e N)
  } deriving (Eq, Show)

