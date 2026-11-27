module Main where

import Data.Bits (complement, rotateR, shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (ord)
import Data.List (foldl', intercalate, isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Word (Word32, Word8)
import Numeric (showHex)
import System.IO (hSetEncoding, stdout, utf8)

data Transaction = Transaction
  { sender   :: String
  , receiver :: String
  , amount   :: Int
  } deriving (Show, Eq)


data Block = Block
  { index        :: Int           
  , timestamp    :: Int           
  , transactions :: [Transaction] 
  , previousHash :: String        
  
  , nonce        :: Int           
  , blockHash    :: String        
  } deriving (Show, Eq)


type Blockchain = [Block]


systemAccount :: String
systemAccount = "SISTEMA"


sha256K :: [Word32]
sha256K =
  [ 0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5
  , 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174
  , 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da
  , 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967
  , 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85
  , 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070
  , 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3
  , 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
  ]


sha256H0 :: [Word32]
sha256H0 =
  [ 0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a
  , 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19 ]

stringToBytes :: String -> [Word8]
stringToBytes = concatMap (encode . ord)
  where
    encode c
      | c < 0x80    = [fromIntegral c]
      | c < 0x800   = [ fromIntegral (0xC0 .|. shiftR c 6)
                      , cont c ]
      | c < 0x10000 = [ fromIntegral (0xE0 .|. shiftR c 12)
                      , cont (shiftR c 6), cont c ]
      | otherwise   = [ fromIntegral (0xF0 .|. shiftR c 18)
                      , cont (shiftR c 12), cont (shiftR c 6), cont c ]
    cont x = fromIntegral (0x80 .|. (x .&. 0x3F))


padMessage :: [Word8] -> [Word8]
padMessage msg = msg ++ [0x80] ++ replicate zeros 0 ++ lenBytes
  where
    len      = length msg
    zeros    = (55 - len) `mod` 64
    bitLen   = fromIntegral len * 8 :: Integer
    lenBytes = [ fromIntegral (bitLen `div` (256 ^ k) `mod` 256) | k <- [7, 6 .. 0 :: Int] ]


chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (a, b) = splitAt n xs in a : chunksOf n b


bytesToWords :: [Word8] -> [Word32]
bytesToWords = map toWord . chunksOf 4
  where toWord = foldl' (\acc b -> shiftL acc 8 .|. fromIntegral b) 0
