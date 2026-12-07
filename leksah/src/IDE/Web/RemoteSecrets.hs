{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- SPDX-License-Identifier: Apache-2.0
--
-- | Where remote access keeps its secrets: the shared token and the HTTPS
-- certificate's private key.  Shared by leksah ("IDE.Web.RemoteAccess") and
-- leksah-cmd (@remote enable|reset|disable@), so it needs nothing but base,
-- bytestring, directory, filepath and process.
--
-- On macOS they are in the login Keychain (service 'keychainService'), not in
-- files: a file in the home directory goes into every backup and every sync
-- of it, in the clear.  They are written through @security -i@, which reads
-- its command from stdin, so a secret is never on a command line (where any
-- process could see it in the process list).  Each is stored hex-encoded,
-- so a PEM's newlines need no quoting.  Elsewhere they stay in owner-only
-- files under @~\/.leksah-0.17@.
--
-- Whether remote access is on is a separate, secret-free file
-- ('remoteOnFile'), so leksah can check it on every request with a @stat@,
-- and notice a new token (its time changes) without asking the Keychain each
-- time.
--
-- Files from before (a token in @remote-access-token@, a key in
-- @remote-tls\/key.pem@) are moved into the Keychain the first time they are
-- read ('readSecret'), and the file deleted once the Keychain gives the same
-- bytes back.
module IDE.Web.RemoteSecrets
  ( Secret(..)
  , readSecret
  , writeSecret
  , deleteSecret
  , secretsDir
  , remoteOnFile
  , devicesFile
  , Device(..)
  , readDevices
  , writeDevices
  ) where

import Control.Exception (IOException, SomeException, catch, try)
import Control.Monad (when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Char (chr, digitToInt, isHexDigit)
import Data.List (intercalate)
import System.Directory (createDirectoryIfMissing, doesFileExist, getHomeDirectory, removeFile)
import System.Exit (ExitCode(..))
import System.FilePath (takeDirectory, (</>))
import System.Info (os)
import System.Process (readProcessWithExitCode)

-- | The two secrets.
data Secret = Token | TlsKey
  deriving (Eq, Show)

-- | Its Keychain account name, and the file it lives in without a Keychain.
secretAccount :: Secret -> String
secretAccount = \case
  Token  -> "token"
  TlsKey -> "tls-key"

secretFile :: Secret -> IO FilePath
secretFile s = (</> case s of Token  -> "remote-access-token"
                              TlsKey -> "remote-tls" </> "key.pem") <$> secretsDir

-- | @~\/.leksah-0.17@ (as "IDE.Paths".@sidecarPath@).
secretsDir :: IO FilePath
secretsDir = (</> ".leksah-0.17") <$> getHomeDirectory

-- | Present while remote access is on.  Holds nothing secret.
remoteOnFile :: IO FilePath
remoteOnFile = (</> "remote-access-on") <$> secretsDir

keychainService :: String
keychainService = "org.leksah.remote-access"

useKeychain :: Bool
useKeychain = os == "darwin"

-- | The secret, if there is one.  On macOS, a secret still in its old file is
-- moved into the Keychain first.
readSecret :: Secret -> IO (Maybe B.ByteString)
readSecret s
  | not useKeychain = readFileSecret s
  | otherwise = keychainRead s >>= \case
      Just v  -> return (Just v)
      Nothing -> readFileSecret s >>= \case
        Nothing -> return Nothing
        Just v  -> do
          ok <- keychainWrite s v
          back <- if ok then keychainRead s else return Nothing
          -- Only once the Keychain gives the same bytes back.
          when (back == Just v) $ secretFile s >>= removeQuietly
          return (Just v)

-- | Store the secret (replacing any).  @prepare@ readies a file for it
-- where there is no Keychain (leksah-cmd makes it owner-only first).
writeSecret :: (FilePath -> IO ()) -> Secret -> B.ByteString -> IO ()
writeSecret prepare s v
  | useKeychain = do
      ok <- keychainWrite s v
      if ok then secretFile s >>= removeQuietly
            else fail ("could not store the " <> secretAccount s <> " in the login Keychain")
  | otherwise = do
      f <- secretFile s
      createDirectoryIfMissing True (takeDirectory f)
      prepare f
      B.writeFile f v

-- | Forget the secret, wherever it is.
deleteSecret :: Secret -> IO ()
deleteSecret s = do
  when useKeychain $ () <$ security ["delete-generic-password", "-s", keychainService, "-a", secretAccount s]
  secretFile s >>= removeQuietly

readFileSecret :: Secret -> IO (Maybe B.ByteString)
readFileSecret s = do
  f <- secretFile s
  ex <- doesFileExist f
  if not ex then return Nothing
  else (Just <$> B.readFile f) `catch` \(_ :: IOException) -> return Nothing

keychainRead :: Secret -> IO (Maybe B.ByteString)
keychainRead s = do
  (code, out) <- security ["find-generic-password", "-s", keychainService, "-a", secretAccount s, "-w"]
  return $ case code of
    ExitSuccess -> unhex (takeWhile isHexDigit out)
    _           -> Nothing

-- | Through @security -i@'s stdin: never on a command line.
keychainWrite :: Secret -> B.ByteString -> IO Bool
keychainWrite s v = do
  r <- try (readProcessWithExitCode "security" ["-i"]
              (unwords ["add-generic-password", "-U", "-s", keychainService
                       , "-a", secretAccount s, "-w", hex v] <> "\n"))
  return $ case r of
    Right (ExitSuccess, _, err) -> null (dropWhile (== '\n') err)
    Right _                     -> False
    Left (_ :: SomeException)   -> False

security :: [String] -> IO (ExitCode, String)
security args = do
  r <- try (readProcessWithExitCode "security" args "")
  return $ case r of
    Right (code, out, _)      -> (code, out)
    Left (_ :: SomeException) -> (ExitFailure 127, "")

hex :: B.ByteString -> String
hex = concatMap (\w -> [digit (w `div` 16), digit (w `mod` 16)]) . B.unpack
  where digit n = "0123456789abcdef" !! fromIntegral n

unhex :: String -> Maybe B.ByteString
unhex t
  | null t || odd (length t) = Nothing
  | otherwise = Just (BC.pack (pairs t))
  where
    pairs (a : b : rest) = chr (digitToInt a * 16 + digitToInt b) : pairs rest
    pairs _ = []

removeQuietly :: FilePath -> IO ()
removeQuietly f = removeFile f `catch` \(_ :: IOException) -> return ()

-- | A phone paired with a code (Workspace ▸ Pair a Phone…): it was given a
-- token of its own, kept here only as its SHA-256, so one phone can be
-- turned away ('IDE.Web.RemoteAccess') without re-pairing the rest.
data Device = Device
  { devId       :: String   -- ^ short and stable: what @remote revoke@ takes
  , devHash     :: String   -- ^ SHA-256 of its token, hex
  , devPairedAt :: String   -- ^ ISO 8601, UTC
  , devName     :: String   -- ^ what its pairing request said it was
  , devAddress  :: String   -- ^ where it paired from
  } deriving (Eq, Show)

-- | @remote-devices@: one tab-separated line per device.  Not secret (the
-- tokens are not in it), but owner-only all the same.
devicesFile :: IO FilePath
devicesFile = (</> "remote-devices") <$> secretsDir

readDevices :: IO [Device]
readDevices = do
  f <- devicesFile
  ex <- doesFileExist f
  if not ex then return [] else do
    t <- (BC.unpack <$> B.readFile f) `catch` \(_ :: IOException) -> return ""
    return [ Device i h p n a | l <- lines t, [i, h, p, n, a] <- [splitTabs l] ]
  where
    splitTabs l = case break (== '\t') l of
      (x, _ : rest) -> x : splitTabs rest
      (x, [])       -> [x]

-- | Replace the list.  @prepare@ as for 'writeSecret'.
writeDevices :: (FilePath -> IO ()) -> [Device] -> IO ()
writeDevices prepare ds = do
  f <- devicesFile
  createDirectoryIfMissing True (takeDirectory f)
  prepare f
  B.writeFile f . BC.pack $ concat
    [ intercalate "\t" (map clean [devId d, devHash d, devPairedAt d, devName d, devAddress d]) <> "\n"
    | d <- ds ]
  where clean = map (\c -> if c == '\t' || c == '\n' then ' ' else c)
