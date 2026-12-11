{-# LANGUAGE RecordWildCards #-}

module Solve where

import Parse
import Data.Sequence (Seq, (><))
import Data.Foldable (toList, foldl')
import qualified Data.Sequence as Seq

main :: IO ()
main = getContents >>= (putStrLn . part1 . parse)

extend :: Seq Char -> Int -> Seq Char
extend input step = input >< suffix where
    suffix = Seq.reverse $ Seq.take step $ Seq.drop (step - 1) input

answer :: Input -> String
answer Input {..} = toList $ password where
    password = Seq.take passwordLength $ Seq.drop (passwordStart - 1) $ head $ dropWhile ((< (passwordStart + passwordLength)). Seq.length ) $ scanl extend (Seq.fromList seed) [1..]

part1 :: Input -> String
part1 = answer

part2 :: Input -> String
part2 input@Input {..} = answer input { passwordStart = passwordStart + 100000000000000 }
