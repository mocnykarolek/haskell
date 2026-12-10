zeby zbuildowac

mkdir -p build
mkdir -p bin

ghc -O2 -Wall -isrc -outputdir build --make app/Main.hs -o bin/hasklab

uruchamianie

./bin/HaskLab


Z HaskLab.Audit: Audit(..), tellAudit, runAudit, evalAudit, Reportable(..) (toReport :: a -> String).
Z HaskLab.Engine: isPrime, isPalindromeBase b n, primes, fibonacci, analyzeNumber :: Integer -> Audit NumberProfile, isWeird, isSumOf2Abundant, biggestNotSumOf2Abundant :: Integer -> Maybe Integer.

Walidacja w parserze, bo funkcje jej nie robią:

palindrome b dla b < 2 → Left (inaczej error),
mod m r dla m = 0 → Left (dzielenie przez 0),
analyze n dla n < 1 → Left (ujemne zawieszają program),
nonabundant n: n < 1 → Left, a duże n jest bardzo wolne (21000 ≈ 30 s), więc dajcie limit np. n ≤ 10000 z komunikatem.
fib zaczyna się od 1, 1.