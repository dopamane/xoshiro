module Data.Random.Xoshiro (xoshiro) where

import Data.Bits
import Data.List.NonEmpty (NonEmpty((:|)))
import qualified Data.List.NonEmpty as NE
import Data.Word

xoshiro :: Word32 -> NonEmpty Word32
xoshiro seed = w :| xoshiro' s'
  where
    (s', w) = next $ jump (0,0,0,seed)

type State = (Word32,Word32,Word32,Word32)

xoshiro' :: State -> [Word32]
xoshiro' = go
  where
    go s = let (s', w) = next s
           in w : go s'

next :: State -> (State, Word32)
next (s0,s1,s2,s3) = ((s0`xor`s3`xor`s1,s1`xor`s2`xor`s0,s2`xor`s1`shiftL`9
  , rotate (s3 `xor` s1) 11)
  , rotate (s1*5) 7 * 9)

jump :: State -> State
jump (s0,s1,s2,s3) = (s0',s1',s2',s3')
  where
    s0' = undefined
    s1' = undefined
    s2' = undefined
    s3' = undefined
