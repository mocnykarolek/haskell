zeby zbuildowac

mkdir -p build
mkdir -p bin

ghc -O2 -Wall -isrc -outputdir build --make app/Main.hs -o bin/hasklab

uruchamianie

./bin/HaskLab

