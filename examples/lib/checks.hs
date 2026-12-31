-- Transitive :import (relative to this file's directory)
:import ./stats.hs as Stats

assertClose :: Double -> Double -> Double -> Either String ()
assertClose tol expected actual
    | abs (expected - actual) <= tol = Right ()
    | otherwise =
        Left ("expected " ++ show expected ++ " (±" ++ show tol ++ "), got " ++ show actual)

checkMean :: [Double] -> Double -> Either String ()
checkMean xs expected = assertClose 1e-9 expected (Stats.mean xs)

runCases :: [(String, Either String ())] -> IO ()
runCases cases =
    case [(name, err) | (name, Left err) <- cases] of
        [] -> putStrLn ("PASS (" ++ show (length cases) ++ " cases)")
        failures -> do
            putStrLn ("FAIL (" ++ show (length failures) ++ "/" ++ show (length cases) ++ " failed)")
            mapM_ (\(name, err) -> putStrLn ("  " ++ name ++ ": " ++ err)) failures
