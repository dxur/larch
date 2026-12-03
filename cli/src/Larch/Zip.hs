{- | Extracting a single member from a .zip without @unzip@.

Zip members are raw DEFLATE streams. A gzip file is the same stream with a
10-byte header and a CRC32 + size trailer, and the zip central directory
holds exactly those two values. So we re-wrap the member as gzip and let
@gzip -d@ inflate it, and gzip verifies the CRC for us.
-}
module Larch.Zip (
    extractMember,
) where

import Control.Exception (bracket)
import Control.Monad
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString qualified as B
import Data.List (isSuffixOf)
import Data.Word (Word32, Word8)
import Larch.Process (requireExe)
import Larch.Term
import System.Exit
import System.IO
import System.Process

data Entry = Entry
    { eName :: String
    , eMethod :: Int
    , eCrc :: Word32
    , eCSize :: Int
    , eUSize :: Word32
    , eOffset :: Int
    }

u16 :: B.ByteString -> Int -> Int
u16 b i = fromIntegral (B.index b i) .|. (fromIntegral (B.index b (i + 1)) `shiftL` 8)

u32 :: B.ByteString -> Int -> Word32
u32 b i = foldr (\k acc -> (acc `shiftL` 8) .|. fromIntegral (B.index b (i + k))) 0 [0 .. 3]

le32 :: Word32 -> [Word8]
le32 w = [fromIntegral ((w `shiftR` s) .&. 0xff) | s <- [0, 8, 16, 24]]

entries :: B.ByteString -> Either String [Entry]
entries z = do
    eocd <- case [i | i <- [B.length z - 22, B.length z - 23 .. max 0 (B.length z - 65557)], i >= 0, u32 z i == 0x06054b50] of
        (i : _) -> Right i
        [] -> Left "not a zip file (no end of central directory)"
    let count = u16 z (eocd + 10)
        cdOff = fromIntegral (u32 z (eocd + 16))
        go 0 _ acc = Right (reverse acc)
        go n off acc
            | u32 z off /= 0x02014b50 = Left "corrupt zip central directory"
            | otherwise =
                let nlen = u16 z (off + 28)
                    elen = u16 z (off + 30)
                    clen = u16 z (off + 32)
                    name = map (toEnum . fromIntegral) (B.unpack (B.take nlen (B.drop (off + 46) z)))
                    e =
                        Entry
                            name
                            (u16 z (off + 10))
                            (u32 z (off + 16))
                            (fromIntegral (u32 z (off + 20)))
                            (u32 z (off + 24))
                            (fromIntegral (u32 z (off + 42)))
                 in go (n - 1 :: Int) (off + 46 + nlen + elen + clen) (e : acc)
    go count cdOff []

{- | @extractMember zip suffix dest@: extract the first member whose name ends
with @suffix@.
-}
extractMember :: FilePath -> String -> FilePath -> IO ()
extractMember zipFile suffix dest = do
    z <- B.readFile zipFile
    es <- either (\e -> throwLarch (zipFile ++ ": " ++ e)) pure (entries z)
    e <- case filter ((suffix `isSuffixOf`) . eName) es of
        (x : _) -> pure x
        [] -> throwLarch (zipFile ++ ": no member named `" ++ suffix ++ "`")
    let lo = eOffset e
    when (u32 z lo /= 0x04034b50) $ throwLarch (zipFile ++ ": corrupt local header")
    let dataStart = lo + 30 + u16 z (lo + 26) + u16 z (lo + 28)
        payload = B.take (eCSize e) (B.drop dataStart z)
    case eMethod e of
        0 -> B.writeFile dest payload
        8 -> do
            gzip <- requireExe "gzip" "decompress downloads"
            let gz =
                    B.concat
                        [ B.pack [0x1f, 0x8b, 8, 0, 0, 0, 0, 0, 0, 3]
                        , payload
                        , B.pack (le32 (eCrc e) ++ le32 (eUSize e))
                        ]
            ec <- bracket (openBinaryFile dest WriteMode) hClose $ \h -> do
                (Just inp, _, _, ph) <-
                    createProcess (proc gzip ["-dc"]){std_in = CreatePipe, std_out = UseHandle h}
                hSetBinaryMode inp True
                B.hPut inp gz
                hClose inp
                waitForProcess ph
            unless (ec == ExitSuccess) $ throwLarch (zipFile ++ ": failed to decompress `" ++ eName e ++ "`")
        m -> throwLarch (zipFile ++ ": unsupported compression method " ++ show m)
