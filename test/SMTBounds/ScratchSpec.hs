module SMTBounds.ScratchSpec (spec) where
import Pipeline.Common
import Golden
import Test.Hspec

-- Programa de prueba
scratch :: String
scratch =
    "function first(buf : &[u32; 4], i : usize) -> u32 {\n" ++
    " return buf[1 : usize];\n" ++
    "}\n"


prog :: String
prog =
    "function first(buf : &[u32; 4], i : usize) -> u32 {\n" ++
    " return buf[i] + buf[0 : usize];\n" ++
    "}\n"
    
-- Lanza el test
spec :: Spec
spec =
    describe "Scratch" $
    it "Reports my first program" $
    goldenJSON "scratch" (runChecksReport scratch)