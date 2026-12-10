module HaskLab.Query ( StreamKind(..), StreamSource(..), Predicate(..), FilterExpr(..), Aggregation(..), Query(..)
    , QueryResult(..), Command(..), CommandResult(..), parseCommand, parseRpn
    , compileFilter, evalQuery, evalCommand) where

import qualified Data.List as L
import Text.Read (readMaybe)

data StreamKind = Primes | Fibonacci | Naturals deriving (Show, Eq)

data StreamSource
    = StreamTake Int StreamKind
    | StreamUpto Integer StreamKind
    deriving (Show, Eq)

data Predicate = IsPrime | IsPalindrome Integer | IsMod Integer Integer | IsWeird | IsAbundant2 deriving (Show, Eq)

data FilterExpr = AlwaysTrue
    | Pred Predicate
    | Not FilterExpr
    | And FilterExpr FilterExpr
    | Or FilterExpr FilterExpr
    deriving (Show, Eq)

data Aggregation = AggList | AggCount | AggSum | AggMax deriving (Show, Eq)

data Query = Query Aggregation StreamSource FilterExpr deriving (Show, Eq)

data QueryResult
    = ResList [Integer]
    | ResCount Integer
    | ResSum Integer
    | ResMax (Maybe Integer)
    deriving (Show, Eq)

data Command = RunQuery Query deriving (Show, Eq)

data CommandResult = QueryOutput QueryResult deriving (Show, Eq)

parseInteger :: String -> Either String Integer
parseInteger text =
    case readMaybe text of
        Just number -> Right number
        Nothing -> Left ("Niepoprawna liczba: " ++ text)

parseStream :: String -> Either String StreamKind
parseStream "primes" = Right Primes
parseStream "fib"    = Right Fibonacci
parseStream "nat"    = Right Naturals
parseStream name     = Left ("Nieznany strumień: " ++ name)

parseAggregation :: String -> Either String Aggregation
parseAggregation "list"  = Right AggList
parseAggregation "count" = Right AggCount
parseAggregation "sum"   = Right AggSum
parseAggregation "max"   = Right AggMax
parseAggregation name    = Left ("Nieznana agregacja: " ++ name)

parseSource :: [String] -> Either String (StreamSource, [String])
parseSource ("take" : countText : streamText : rest) = do
    count <- parseInteger countText
    stream <- parseStream streamText
    Right (StreamTake (fromInteger count) stream, rest)
    if count < 0
        then Left "Liczba take nie może być ujemna."
        else if count > toInteger (maxBound :: Int)
            then Left "Liczba take jest za duża."
            else Right (StreamTake (fromInteger count) stream, rest)

parseSource ("upto" : limitText : streamText : rest) = do
    limit <- parseInteger limitText
    stream <- parseStream streamText
    Right (StreamUpto limit stream, rest)

parseSource _ = Left "Oczekiwano: take <k> <strumień> albo upto <limit> <strumień>."

parseRpn :: [String] -> [FilterExpr] -> Either String FilterExpr
parseRpn [] [result] = Right result
parseRpn [] _ = Left "ONP musi zostawić dokładnie jedno wyrażenie."

parseRpn ("NOT" : tokens) (a : stack) = parseRpn tokens (Not a : stack)
parseRpn ("NOT" : _) _ = Left "NOT wymaga jednego argumentu."

parseRpn ("AND" : tokens) (right : left : stack) = parseRpn tokens (And left right : stack)
parseRpn ("AND" : _) _ = Left "AND wymaga dwóch argumentów."

parseRpn ("OR" : tokens) (right : left : stack) = parseRpn tokens (Or left right : stack)
parseRpn ("OR" : _) _ = Left "OR wymaga dwóch argumentów."

parseRpn ("prime" : tokens) stack = parseRpn tokens (Pred IsPrime : stack)
parseRpn ("weird" : tokens) stack = parseRpn tokens (Pred IsWeird : stack)
parseRpn ("abundant2" : tokens) stack = parseRpn tokens (Pred IsAbundant2 : stack)

parseRpn ("palindrome" : baseText : tokens) stack = do
    base <- parseInteger baseText
    if base < 2
        then Left "Podstawa musi być co najmniej 2."
        else parseRpn tokens (Pred (IsPalindrome base) : stack)
parseRpn ("palindrome" : _) _ = Left "Użycie: palindrome <podstawa>."

parseRpn ("mod" : modulusText : remainderText : tokens) stack = do
    modulus <- parseInteger modulusText
    remainder <- parseInteger remainderText
    if modulus <= 0
        then Left "Moduł musi być dodatni."
        else parseRpn tokens (Pred (IsMod modulus remainder) : stack)
parseRpn ("mod" : _) _ = Left "Użycie: mod <dzielnik> <reszta>."

parseRpn (token : _) _ = Left ("Nieznany token filtra: " ++ token)

parseCommand :: String -> Either String Command
parseCommand input =
    case words input of
        aggregationText : sourceTokens -> do
            aggregation <- parseAggregation aggregationText
            (source, filterTokens) <- parseSource sourceTokens
            filterExpr <-
                if null filterTokens
                    then Right AlwaysTrue
                    else parseRpn filterTokens []
            Right (RunQuery (Query aggregation source filterExpr))

        [] ->
            Left "Puste polecenie."

compileFilter :: FilterExpr -> Integer -> Bool
compileFilter AlwaysTrue = const True
compileFilter (Pred IsPrime) = isPrime
compileFilter (Pred (IsPalindrome base)) = isPalindromeBase base
compileFilter (Pred (IsMod modulus remainder)) = \number -> number `mod` modulus == remainder
compileFilter (Pred IsWeird) = isWeird
compileFilter (Pred IsAbundant2) = isAbundant2
compileFilter (Not expr) = not . compileFilter expr
compileFilter (And left right) = \number -> compileFilter left number && compileFilter right number
compileFilter (Or left right) = \number -> compileFilter left number || compileFilter right number

streamValues :: StreamKind -> [Integer]
streamValues Primes    = primes
streamValues Fibonacci = fibonacci
streamValues Naturals  = [1 ..]

sourceValues :: StreamSource -> [Integer]
sourceValues (StreamTake count kind) =
    take count (streamValues kind)
sourceValues (StreamUpto limit kind) =
    takeWhile (<= limit) (streamValues kind)

aggregate :: Aggregation -> [Integer] -> QueryResult
aggregate AggList values = ResList values
aggregate AggCount values = ResCount (L.foldl' (\count _ -> count + 1) 0 values)
aggregate AggSum values = ResSum (L.foldl' (+) 0 values)
aggregate AggMax values = ResMax (L.foldl' maxMaybe Nothing values)
  where
    maxMaybe Nothing number = Just number
    maxMaybe (Just current) number = Just (max current number)

evalQuery :: Query -> Audit QueryResult
evalQuery (Query aggregation source filterExpr) = do
    let predicate = compileFilter filterExpr
        values =
            case source of
                StreamTake count kind ->
                    take count (filter predicate (streamValues kind))
                StreamUpto limit kind ->
                    filter predicate (takeWhile (<= limit) (streamValues kind))
        result = aggregate aggregation values
    tellAudit ("Źródło: " ++ show source)
    tellAudit ("Filtr: " ++ show filterExpr)
    return result

isWeird :: Integer -> Bool
isWeird number = classifyNumber number == Abundant && not (canSumTo number (properDivisors number))

canSumTo :: Integer -> [Integer] -> Bool
canSumTo target values = target `elem` reachableSums values
  where
    reachableSums [] = [0]
    reachableSums (x : xs) =
        let previous = reachableSums xs
        in previous ++ map (+ x) previous

isAbundant2 :: Integer -> Bool
isAbundant2 number = any isPair [1 .. number `div` 2]
  where
    isPair a =
        classifyNumber a == Abundant && classifyNumber (number - a) == Abundant

evalCommand :: Command -> Audit CommandResult
evalCommand (RunQuery query) = do
    result <- evalQuery query
    return (QueryOutput result)