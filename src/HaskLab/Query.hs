module HaskLab.Query ( StreamKind(..), StreamSource(..), Predicate(..), FilterExpr(..), Aggregation(..), Query(..)
    , QueryResult(..), Command(..), CommandResult(..), parseCommand, parseRpn
    , compileFilter, evalQuery, evalCommand) where

import qualified Data.List as L
import Text.Read (readMaybe)
import HaskLab.Engine
    ( NonAbundantResult
    , NumberProfile
    , analyzeNonAbundant
    , analyzeNumber
    , fibonacci
    , isPalindromeBase
    , isPrime
    , isSumOf2Abundant
    , isWeird
    , primes
    )
import HaskLab.Audit (Audit, Reportable(..), tellAudit)
    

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

data Command
    = RunQuery Query
    | Analyze Integer
    | NonAbundant Integer
    | SetTrace Bool
    | ShowHelp
    | Quit
    | EmptyCommand
    deriving (Show, Eq)

data CommandResult
    = QueryOutput QueryResult
    | ProfileOutput NumberProfile
    | NonAbundantOutput NonAbundantResult
    | InfoOutput String
    deriving (Show, Eq)

instance Reportable QueryResult where
    toReport (ResList values)  = "Wynik: " ++ show values
    toReport (ResCount count)  = "Wynik: " ++ show count
    toReport (ResSum total)    = "Wynik: " ++ show total
    toReport (ResMax (Just m)) = "Wynik: " ++ show m
    toReport (ResMax Nothing)  = "Wynik: brak (pusty zbior wynikowy)"

instance Reportable CommandResult where
    toReport (QueryOutput res)       = toReport res
    toReport (ProfileOutput prof)    = toReport prof
    toReport (NonAbundantOutput res) = toReport res
    toReport (InfoOutput msg)        = msg

parseInteger :: String -> Either String Integer
parseInteger text =
    case readMaybe text of
        Just number -> Right number
        Nothing -> Left ("Niepoprawna liczba: " ++ text)

parseStream :: String -> Either String StreamKind
parseStream "primes" = Right Primes
parseStream "fib"    = Right Fibonacci
parseStream "nat"    = Right Naturals
parseStream name     = Left ("Nieznany strumien: " ++ name)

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
    if count < 0
        then Left "Liczba take nie moze byc ujemna."
        else if count > toInteger (maxBound :: Int)
            then Left "Liczba take jest za duza."
            else Right (StreamTake (fromInteger count) stream, rest)

parseSource ("upto" : limitText : streamText : rest) = do
    limit <- parseInteger limitText
    stream <- parseStream streamText
    Right (StreamUpto limit stream, rest)

parseSource _ = Left "Oczekiwano: take <k> <strumien> albo upto <limit> <strumien>."

parseRpn :: [String] -> [FilterExpr] -> Either String FilterExpr
parseRpn [] [result] = Right result
parseRpn [] _ = Left "ONP musi zostawic dokladnie jedno wyrazenie."

parseRpn ("NOT" : tokens) (a : stack) = parseRpn tokens (Not a : stack)
parseRpn ("NOT" : _) _ = Left "NOT wymaga jednego argumentu."

parseRpn ("AND" : tokens) (right : left : stack) = parseRpn tokens (And left right : stack)
parseRpn ("AND" : _) _ = Left "AND wymaga dwoch argumentow."

parseRpn ("OR" : tokens) (right : left : stack) = parseRpn tokens (Or left right : stack)
parseRpn ("OR" : _) _ = Left "OR wymaga dwoch argumentow."

parseRpn ("prime" : tokens) stack = parseRpn tokens (Pred IsPrime : stack)
parseRpn ("weird" : tokens) stack = parseRpn tokens (Pred IsWeird : stack)
parseRpn ("abundant2" : tokens) stack = parseRpn tokens (Pred IsAbundant2 : stack)

parseRpn ("palindrome" : baseText : tokens) stack = do
    base <- parseInteger baseText
    if base < 2
        then Left "Podstawa musi byc co najmniej 2."
        else parseRpn tokens (Pred (IsPalindrome base) : stack)
parseRpn ("palindrome" : _) _ = Left "Uzycie: palindrome <podstawa>."

parseRpn ("mod" : modulusText : remainderText : tokens) stack = do
    modulus <- parseInteger modulusText
    remainder <- parseInteger remainderText
    if modulus <= 0
        then Left "Modul musi byc dodatni."
        else parseRpn tokens (Pred (IsMod modulus remainder) : stack)
parseRpn ("mod" : _) _ = Left "Uzycie: mod <dzielnik> <reszta>."

parseRpn (token : _) _ = Left ("Nieznany token filtra: " ++ token)

parseCommand :: String -> Either String Command
parseCommand input =
    case words input of
        [] ->
            Right EmptyCommand
        [":quit"] ->
            Right Quit
        ":quit" : _ ->
            Left "Uzycie: :quit"
        [":help"] ->
            Right ShowHelp
        ":help" : _ ->
            Left "Uzycie: :help"
        [":trace", "on"] ->
            Right (SetTrace True)
        [":trace", "off"] ->
            Right (SetTrace False)
        ":trace" : _ ->
            Left "Uzycie: :trace on | :trace off"
        (':' : rest) : _ ->
            Left ("Nieznane polecenie REPL: :" ++ rest ++ ". Wpisz :help.")
        ["analyze", nText] -> do
            n <- parseInteger nText
            if n < 1
                then Left "Argument polecenia analyze musi byc liczba calkowita >= 1."
                else Right (Analyze n)
        "analyze" : _ ->
            Left "Uzycie: analyze <n> (gdzie n >= 1)."
        ["nonabundant", nText] -> do
            n <- parseInteger nText
            if n < 1
                then Left "Argument polecenia nonabundant musi byc liczba calkowita >= 1."
                else if n > 50000
                    then Left "Limit dla polecenia nonabundant wynosi 50000."
                    else Right (NonAbundant n)
        "nonabundant" : _ ->
            Left "Uzycie: nonabundant <n> (gdzie 1 <= n <= 50000)."
        aggregationText : sourceTokens -> do
            aggregation <- parseAggregation aggregationText
            (source, filterTokens) <- parseSource sourceTokens
            filterExpr <-
                if null filterTokens
                    then Right AlwaysTrue
                    else parseRpn filterTokens []
            Right (RunQuery (Query aggregation source filterExpr))

compileFilter :: FilterExpr -> Integer -> Bool
compileFilter AlwaysTrue = const True
compileFilter (Pred IsPrime) = isPrime
compileFilter (Pred (IsPalindrome base)) = isPalindromeBase base
compileFilter (Pred (IsMod modulus remainder)) = \number -> number `mod` modulus == remainder
compileFilter (Pred IsWeird) = isWeird
compileFilter (Pred IsAbundant2) = isSumOf2Abundant
compileFilter (Not expr) = not . compileFilter expr
compileFilter (And left right) =
    let fLeft  = compileFilter left
        fRight = compileFilter right
    in \number -> fLeft number && fRight number
compileFilter (Or left right) =
    let fLeft  = compileFilter left
        fRight = compileFilter right
    in \number -> fLeft number || fRight number

streamValues :: StreamKind -> [Integer]
streamValues Primes    = primes
streamValues Fibonacci = fibonacci
streamValues Naturals  = [1 ..]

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
    tellAudit ("Zrodlo: " ++ show source)
    tellAudit ("Filtr: " ++ show filterExpr)
    return result

evalCommand :: Command -> Audit CommandResult
evalCommand (RunQuery query) = QueryOutput <$> evalQuery query
evalCommand (Analyze n)      = ProfileOutput <$> analyzeNumber n
evalCommand (NonAbundant n)  = NonAbundantOutput <$> analyzeNonAbundant n
evalCommand (SetTrace True)  = return (InfoOutput "[INFO] Sledzenie monady Audit: WLACZONE")
evalCommand (SetTrace False) = return (InfoOutput "[INFO] Sledzenie monady Audit: WYLACZONE")
evalCommand ShowHelp         = return (InfoOutput "[INFO] Uzyj :help w REPL.")
evalCommand Quit             = return (InfoOutput "[INFO] Do widzenia.")
evalCommand EmptyCommand     = return (InfoOutput "")
