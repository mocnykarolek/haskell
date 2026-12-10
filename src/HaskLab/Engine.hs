module HaskLab.Engine
    ( NumberProfile(..)
    , NumberClass(..)
    , NonAbundantResult(..)
    , divisors
    , properDivisors
    , aliquotSum
    , classifyNumber
    , primes
    , isPrime
    , primeFactors
    , toDigitsBase
    , isPalindromeBase
    , fibonacci
    , analyzeNumber
    , isWeird
    , isSumOf2Abundant
    , biggestNotSumOf2Abundant
    , analyzeNonAbundant
    ) where

import HaskLab.Audit (Audit, Reportable(..), evalAudit, tellAudit)
data NumberClass = Deficient | Perfect | Abundant deriving (Show, Eq)
data NumberProfile = NumberProfile{
    value :: Integer,
    klasa :: NumberClass,
    primeFac :: [(Integer, Int)],
    isPalindrome10 :: Bool,
    isPalindrome2 :: Bool } deriving (Show, Eq)



divisors :: Integer -> [Integer]
divisors n
    | n <= 0    = []
    | otherwise = small ++ reverse large
  where
    roots = filter (\d -> n `mod` d == 0) (takeWhile (\d -> d * d <= n) [1 ..])
    small = roots
    large = [n `div` d | d <- roots, d * d /= n]

properDivisors :: Integer -> [Integer]
properDivisors input = filter (\x -> x /= input) (divisors input)
    
        
aliquotSum :: Integer -> Integer
aliquotSum input =  sum (properDivisors input)

classifyNumber :: Integer -> NumberClass
classifyNumber input 
    | input > suma = Deficient
    | input < suma = Abundant
    | otherwise = Perfect
    where
        suma = aliquotSum input
        
    

primes :: [Integer]
primes = 2 : 3 : filter isPrimeByStream [5, 7 ..]
  where
    isPrimeByStream n =
        all (\p -> n `mod` p /= 0) (takeWhile (\p -> p * p <= n) primes)

-- np.: pierwsze 10 liczb pierwszych
-- take 10 primes -> [2,3,5,7,11,13,17,19,23,29]


isPrime :: Integer -> Bool
isPrime n
    | n < 2                    = False
    | n == 2 || n == 3         = True
    | even n || n `mod` 3 == 0 = False
    | otherwise                = go 5
  where
    go d
        | d * d > n                              = True
        | n `mod` d == 0 || n `mod` (d + 2) == 0 = False
        | otherwise                              = go (d + 6)


-- rozkład liczby n na liste par (czynnik pierwszy, wykładnik)
primeFactors :: Integer -> [(Integer, Int)]
primeFactors n
    | n < 2     = []
    | otherwise = go n primes
  where
    go 1 _ = []
    go m (p:restPs) 
        | p * p > m      = [(m, 1)]
        | m `mod` p == 0 = let (e, m') = stripFactor m p 0
                           in (p, e) : go m' restPs
        | otherwise      = go m restPs
    go _ [] = []

    stripFactor m p acc
        | m `mod` p == 0 = stripFactor (m `div` p) p (acc + 1)
        | otherwise      = (acc, m)


-- Rozkład liczby n >= 0 na listę cyfr w systemie o podstawie b (od najbardziej znaczącej)
toDigitsBase :: Integer -> Integer -> [Integer]
toDigitsBase b n
    | b < 2     = error "Podstawa systemu musi wynosic co najmniej 2"
    | n == 0    = [0]
    | otherwise = reverse (go n)
  where
    go 0 = []
    go m = let (q, r) = m `divMod` b in r : go q

-- czy palindrom w systemie o podstawie b?
isPalindromeBase :: Integer -> Integer -> Bool
isPalindromeBase b n = let ds = toDigitsBase b n in ds == reverse ds


fibonacci :: [Integer]                                                                                                                                                                                                                                                                                      
fibonacci = 1 : 1 : zipWith (+) fibonacci (drop 1 fibonacci)


instance Reportable NumberProfile where
    toReport p = wynikR ++ klasaR ++ czynnikiR ++ palindromy
        where
            wynikR = "Wynik: " ++  show (value p)
            klasaR = " | Klasa: " ++ show (klasa p )
            czynnikiR = " | Czynniki: " ++ show (primeFac p )
            palindromyString :: NumberProfile -> String
            palindromyString p' =
                let p10 = if isPalindrome10 p'
                        then "Tak"
                        else "Nie"
                    p2 = if isPalindrome2 p'
                        then "Tak"
                        else "Nie"
                in p10 ++ "/" ++ p2

            palindromy = " | Palindrom(10/2): " ++ palindromyString p

analyzeNumber :: Integer -> Audit NumberProfile
analyzeNumber val = do
    let suma = aliquotSum val
    tellAudit ("Klasyfikacja dzielnikowa: " ++ (show (classifyNumber val)) ++ " (s(" ++ (show val) ++ ") = " ++ (show suma) ++ ")")
    let faktoryzacja = primeFactors val 
    tellAudit ("Faktoryzacja: " ++ show faktoryzacja)
    return (NumberProfile { value = val, klasa = (classifyNumber val), primeFac = faktoryzacja, isPalindrome10 = (isPalindromeBase 10 val), isPalindrome2 = (isPalindromeBase 2 val) })


        
isAbundant :: Integer -> Bool
isAbundant n = n > 0 && aliquotSum n > n


-- czy z malejącej listy liczb można wybrać podzbiór o sumie target
canSumTo :: Integer -> [Integer] -> Bool
canSumTo target xs = go target xs (sum xs)
  where
    go 0 _ _ = True
    go _ [] _ = False
    go t (d:ds) remSum
        | t < 0 || t > remSum = False
        | otherwise           = go (t - d) ds (remSum - d) || go t ds (remSum - d)

isSemiperfect :: Integer -> Bool
isSemiperfect n
    | excess < 0  = False
    | excess == 0 = True
    | otherwise   = canSumTo excess (reverse (filter (<= excess) divs))
  where
    divs   = properDivisors n
    excess = sum divs - n

isWeird :: Integer -> Bool
isWeird n = isAbundant n && not (isSemiperfect n)

-- take 5 (filter isWeird [1..]) ==> [70, 836, 4030, 5830, 7192]

isSumOf2Abundant :: Integer -> Bool
isSumOf2Abundant n = any (\x -> isAbundant x && isAbundant (n - x)) lista
  where
    lista = [12 .. n `div` 2]

data NonAbundantResult = NonAbundantResult
    { naLimit         :: Integer
    , naAbundantCount :: Int
    , naLargest       :: Maybe Integer
    } deriving (Show, Eq)

instance Reportable NonAbundantResult where
    toReport res = case naLargest res of
        Just val ->
            "Wynik: " ++ show val
                ++ " (limit: " ++ show (naLimit res)
                ++ ", liczb obfitych <= limit: " ++ show (naAbundantCount res) ++ ")"
        Nothing ->
            "Wynik: brak (limit: " ++ show (naLimit res) ++ ")"

hasTwoSum :: Integer -> [Integer] -> [Integer] -> Bool
hasTwoSum target = go
  where
    go (a:as) (b:bs)
        | a > b       = False
        | s == target = True
        | s < target  = go as (b:bs)
        | otherwise   = go (a:as) bs
      where
        s = a + b
    go _ _ = False

findFirstNonSum :: [Integer] -> [Integer] -> [Integer] -> Maybe Integer
findFirstNonSum [] _ _ = Nothing
findFirstNonSum (x:xs) abAsc abDesc
    | hasTwoSum x abAsc trimmedDesc = findFirstNonSum xs abAsc trimmedDesc
    | otherwise                     = Just x
  where
    trimmedDesc = dropWhile (> x - 12) abDesc

analyzeNonAbundant :: Integer -> Audit NonAbundantResult
analyzeNonAbundant n = do
    tellAudit ("Szukanie najwiekszej liczby <= " ++ show n ++ " niebedacej suma dwoch liczb obfitych")
    let abundants = filter isAbundant [12 .. n]
        abCount   = length abundants
    tellAudit ("Wyznaczono " ++ show abCount ++ " liczb obfitych w przedziale [1.." ++ show n ++ "]")
    let revAbundants = reverse abundants
        candidates   = [n, n - 1 .. 1]
        found        = findFirstNonSum candidates abundants revAbundants
    case found of
        Just val ->
            tellAudit ("Znaleziono wynik: " ++ show val
                ++ " (sprawdzono " ++ show (n - val + 1)
                ++ " kandydatow od " ++ show n ++ " w dol)")
        Nothing ->
            tellAudit ("Nie znaleziono zadnej liczby w przedziale [1.." ++ show n ++ "]")
    return NonAbundantResult
        { naLimit         = n
        , naAbundantCount = abCount
        , naLargest       = found
        }

biggestNotSumOf2Abundant :: Integer -> Maybe Integer
biggestNotSumOf2Abundant = naLargest . evalAudit . analyzeNonAbundant
