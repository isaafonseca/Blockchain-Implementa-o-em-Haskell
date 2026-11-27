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

sigma0, sigma1, bigSigma0, bigSigma1 :: Word32 -> Word32
sigma0    x = rotateR x 7  `xor` rotateR x 18 `xor` shiftR x 3
sigma1    x = rotateR x 17 `xor` rotateR x 19 `xor` shiftR x 10
bigSigma0 x = rotateR x 2  `xor` rotateR x 13 `xor` rotateR x 22
bigSigma1 x = rotateR x 6  `xor` rotateR x 11 `xor` rotateR x 25

ch, maj :: Word32 -> Word32 -> Word32 -> Word32
ch  x y z = (x .&. y) `xor` (complement x .&. z)
maj x y z = (x .&. y) `xor` (x .&. z) `xor` (y .&. z)

schedule :: [Word32] -> [Word32]
schedule w16 = ws
  where
    ws = w16 ++ [ sigma1 (ws !! (i - 2)) + ws !! (i - 7)
                  + sigma0 (ws !! (i - 15)) + ws !! (i - 16)
                | i <- [16 .. 63] ]

compress :: [Word32] -> [Word32] -> [Word32]
compress hs chunk = zipWith (+) hs (foldl' step hs (zip sha256K (schedule chunk)))
  where
    step [a, b, c, d, e, f, g, h] (k, w) =
      let t1 = h + bigSigma1 e + ch e f g + k + w
          t2 = bigSigma0 a + maj a b c
      in [t1 + t2, a, b, c, d + t1, e, f, g]
    step s _ = s

toHex32 :: Word32 -> String
toHex32 w = let s = showHex w "" in replicate (8 - length s) '0' ++ s

sha256 :: String -> String
sha256 msg = concatMap toHex32 final
  where
    blocks = chunksOf 16 (bytesToWords (padMessage (stringToBytes msg)))
    final  = foldl' compress sha256H0 blocks

txToString :: Transaction -> String
txToString (Transaction s r a) = s ++ "->" ++ r ++ ":" ++ show a

blockPayload :: Block -> String
blockPayload b = intercalate "|"
  [ show (index b)
  , show (timestamp b)
  , intercalate ";" (map txToString (transactions b))
  , previousHash b
  , show (nonce b)
  ]

calculateHash :: Block -> String
calculateHash = sha256 . blockPayload

difficulty :: Int
difficulty = 3

meetsDifficulty :: Int -> String -> Bool
meetsDifficulty d h = replicate d '0' `isPrefixOf` h

mineBlock :: Int -> Block -> Block
mineBlock d b = go 0
  where
    go n =
      let candidate = b { nonce = n }
          h         = calculateHash candidate
      in if meetsDifficulty d h
           then candidate { blockHash = h }
           else go (n + 1)

zeroHash :: String
zeroHash = replicate 64 '0'

genesisBlock :: Int -> Block
genesisBlock d = mineBlock d (Block 0 0 [] zeroHash 0 "")

newBlockchain :: Int -> Blockchain
newBlockchain d = [genesisBlock d]

latestBlock :: Blockchain -> Block
latestBlock = last

addBlock :: Int -> Int -> [Transaction] -> Blockchain -> Blockchain
addBlock d ts txs chain = chain ++ [mineBlock d newBlock]
  where
    prev     = latestBlock chain
    newBlock = Block (index prev + 1) ts txs (blockHash prev) 0 ""

sampleChain :: Int -> Blockchain
sampleChain d =
    addBlock d 3 [Transaction "Bruno" "Carla" 10]
  . addBlock d 2 [Transaction "Alice" "Bruno" 25, Transaction "Alice" "Carla" 5]
  . addBlock d 1 [Transaction systemAccount "Alice" 100]
  $ newBlockchain d

data ValidationError
  = BadGenesis
  | BadIndex Int
  | BrokenLink Int
  | BadHash Int
  | BadDifficulty Int
  deriving (Show, Eq)

validateBlock :: Int -> Block -> Block -> [ValidationError]
validateBlock d prev cur =
     [ BadIndex i      | index cur /= index prev + 1 ]
  ++ [ BrokenLink i    | previousHash cur /= blockHash prev ]
  ++ [ BadHash i       | blockHash cur /= calculateHash cur ]
  ++ [ BadDifficulty i | not (meetsDifficulty d (blockHash cur)) ]
  where i = index cur

validateChain :: Int -> Blockchain -> [ValidationError]
validateChain _ []             = [BadGenesis]
validateChain d chain@(g : rest) =
     [ BadGenesis | index g /= 0 || previousHash g /= zeroHash ]
  ++ [ BadHash 0  | blockHash g /= calculateHash g ]
  ++ concat (zipWith (validateBlock d) chain rest)

isValidChain :: Int -> Blockchain -> Bool
isValidChain d = null . validateChain d

tamperTransaction :: Int -> Int -> Blockchain -> Blockchain
tamperTransaction i newAmount = map tamper
  where
    tamper b
      | index b == i, (t : ts) <- transactions b =
          b { transactions = t { amount = newAmount } : ts }
      | otherwise = b

rehashBlock :: Int -> Blockchain -> Blockchain
rehashBlock i = map fix
  where
    fix b | index b == i = b { blockHash = calculateHash b }
          | otherwise    = b

describeError :: ValidationError -> String
describeError BadGenesis        = "bloco gênesis inválido"
describeError (BadIndex i)      = "bloco " ++ show i ++ ": índice fora de sequência"
describeError (BrokenLink i)    = "bloco " ++ show i ++ ": elo quebrado (previousHash não confere)"
describeError (BadHash i)       = "bloco " ++ show i ++ ": hash não confere com o conteúdo"
describeError (BadDifficulty i) = "bloco " ++ show i ++ ": prova de trabalho inválida"

type Balances = Map.Map String Int

applyTx :: Balances -> Transaction -> Balances
applyTx m (Transaction s r a) =
  Map.insertWith (+) r a (Map.insertWith (+) s (negate a) m)

computeBalances :: Blockchain -> Balances
computeBalances = foldl' applyTx Map.empty . concatMap transactions

overdrawn :: Blockchain -> [String]
overdrawn chain =
  [ n | (n, v) <- Map.toList (computeBalances chain), n /= systemAccount, v < 0 ]
  
showBlock :: Block -> String
showBlock b = unlines
  [ "  Bloco #" ++ show (index b)
  , "    transações   : " ++ (if null (transactions b) then "(nenhuma)"
                              else intercalate ", " (map txToString (transactions b)))
  , "    previousHash : " ++ take 16 (previousHash b) ++ "..."
  , "    nonce        : " ++ show (nonce b)
  , "    hash         : " ++ take 16 (blockHash b) ++ "..."
  ]

showChain :: Blockchain -> String
showChain = concatMap showBlock

report :: Int -> Blockchain -> IO ()
report d chain = case validateChain d chain of
  [] -> putStrLn "  Resultado: cadeia VÁLIDA."
  es -> do
    putStrLn "  Resultado: cadeia INVÁLIDA."
    mapM_ (putStrLn . ("   - " ++) . describeError) es


main :: IO ()
main = do
  hSetEncoding stdout utf8
  putStrLn "=== Blockchain simplificada em Haskell ==="
  putStrLn $ "SHA-256(\"abc\") = " ++ sha256 "abc"
  putStrLn $ "Dificuldade (zeros iniciais): " ++ show difficulty

  putStrLn "\n--- 1. Cadeia minerada ---"
  let chain = sampleChain difficulty
  putStr (showChain chain)

  putStrLn "\n--- 2. Validação da cadeia original ---"
  report difficulty chain

  putStrLn "\n--- 3. Saldos ---"
  mapM_ (\(n, v) -> putStrLn ("  " ++ n ++ ": " ++ show v)) (Map.toList (computeBalances chain))
  putStrLn $ "  Saldos negativos (exceto SISTEMA): " ++ show (overdrawn chain)

  putStrLn "\n--- 4. Adulteração: bloco 2 passa a transferir 9999 ---"
  let tampered = tamperTransaction 2 9999 chain
  report difficulty tampered

  putStrLn "\n--- 5. O atacante recalcula o hash do bloco 2 ---"
  report difficulty (rehashBlock 2 tampered)
  putStrLn "  (o elo com o bloco 3 continua quebrado: seria preciso re-minerar"
  putStrLn "   todos os blocos seguintes)"
