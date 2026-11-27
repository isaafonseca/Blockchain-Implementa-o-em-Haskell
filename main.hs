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

