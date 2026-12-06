import Data.Bits (shiftR, xor)
import Data.Char (ord)
import Data.List (intercalate, sort)
import Data.Word (Word64)

przypiszGrupe :: [Integer] -> Char
przypiszGrupe indeksy = "ABCDEF" !! fromIntegral (mix64 fnvHash `mod` 6)
  where
    klucz :: String
    klucz = intercalate "-" (map show (sort indeksy))

    fnvHash :: Word64
    fnvHash = foldl (\h c -> (h `xor` fromIntegral (ord c)) * 1099511628211) 14695981039346656037 klucz

    mix64 :: Word64 -> Word64
    mix64 z0 =
      let z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
          z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
       in z2 `xor` (z2 `shiftR` 31)

main :: IO ()
main = do
  -- Podmień poniższą listę na numery indeksów członków Waszego zespołu:
  let mojZespol = [208226, 208556, 208245]
  putStrLn ("Wasz wariant zadania: " ++ [przypiszGrupe mojZespol])