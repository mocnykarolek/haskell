module Main (main) where

import Control.Monad (when)
import System.IO (hFlush, isEOF, stdout)
import HaskLab.Audit (Audit, Reportable(..), runAudit)
import HaskLab.Engine (analyzeNonAbundant, analyzeNumber)
import HaskLab.Query (Command(..), evalQuery, parseCommand)

main :: IO ()
main = do
    putStrLn "HaskLab REPL - wpisz :help, aby zobaczyc dostepne polecenia."
    replLoop False

replLoop :: Bool -> IO ()
replLoop traceOn = do
    putStr "hasklab> "
    hFlush stdout
    eof <- isEOF
    if eof
        then putStrLn ""
        else do
            line <- getLine
            handleCommand traceOn (parseCommand line)

handleCommand :: Bool -> Either String Command -> IO ()
handleCommand traceOn (Left err) = do
    putStrLn ("[BLAD] " ++ err)
    replLoop traceOn
handleCommand traceOn (Right EmptyCommand) =
    replLoop traceOn
handleCommand _ (Right Quit) =
    putStrLn "[INFO] Do widzenia."
handleCommand traceOn (Right ShowHelp) = do
    putStr helpText
    replLoop traceOn
handleCommand _ (Right (SetTrace flag)) = do
    let statusText = if flag then "WLACZONE" else "WYLACZONE"
    putStrLn ("[INFO] Sledzenie monady Audit: " ++ statusText)
    replLoop flag
handleCommand traceOn (Right (RunQuery query)) = do
    printAudited traceOn (evalQuery query)
    replLoop traceOn
handleCommand traceOn (Right (Analyze n)) = do
    printAudited traceOn (analyzeNumber n)
    replLoop traceOn
handleCommand traceOn (Right (NonAbundant n)) = do
    printAudited traceOn (analyzeNonAbundant n)
    replLoop traceOn

printAudited :: Reportable a => Bool -> Audit a -> IO ()
printAudited traceOn audited = do
    let (result, logs) = runAudit audited
    when traceOn $
        mapM_ (\entry -> putStrLn ("[AUDIT] " ++ entry)) logs
    putStrLn (toReport result)

helpText :: String
helpText = unlines
    [ "Dostepne polecenia:"
    , "  <agg> take <k> <strumien> [ONP...]   - pierwsze k elementow spelniajacych filtr"
    , "  <agg> upto <lim> <strumien> [ONP...] - elementy <= lim spelniajace filtr"
    , "    <agg>      : list | count | sum | max"
    , "    <strumien> : primes | fib | nat"
    , "    predykaty  : prime | palindrome <b> | mod <m> <r> | weird | abundant2"
    , "    operatory  : NOT | AND | OR"
    , "  analyze <n>                          - pelny profil liczby n (>= 1)"
    , "  nonabundant <n>                      - najwieksza liczba <= n niebedaca suma 2 liczb obfitych"
    , "  :trace on | :trace off               - wlacza/wylacza sledzenie monady Audit"
    , "  :help                                - wyswietla te pomoc"
    , "  :quit                                - konczy program"
    ]
