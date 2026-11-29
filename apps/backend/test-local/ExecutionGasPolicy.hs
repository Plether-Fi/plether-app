-- Offline adapter used by the bytecode replay. Imports the actual policy
-- from Plether.AA.Policy used by KernelGateway; no JavaScript policy model.
import Plether.AA.Policy (executionGasWithHeadroom)
import System.Environment (getArgs)

main :: IO ()
main = do
  [estimate] <- getArgs
  either (fail . show) print $ executionGasWithHeadroom (read estimate)
