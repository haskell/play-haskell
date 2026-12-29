{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Main where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket, finally, try)
import Control.Monad (void)
import qualified Data.Aeson as J
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Short as BSS
import Data.List (isInfixOf, sort)
import Data.Text (Text)
import Data.Word (Word8)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types (HeaderName, Method, hContentType, methodGet, methodPost, statusCode)
import Network.Socket
import System.Directory
import System.Exit (ExitCode(..), die)
import System.FilePath ((</>), takeDirectory)
import System.IO
import System.Posix.Files (setFileMode)
import System.Process
import System.Timeout (timeout)

import PlayHaskellTypes
import PlayHaskellTypes.Sign (PublicKey, SecretKey)
import qualified PlayHaskellTypes.Sign as Sign
import Snap.Server.Utils.Hex


-- Stands in for bwrap-files/stage-1.sh so tests run without bubblewrap or GHCs.
fakeStage1 :: String
fakeStage1 = unlines
  [ "#!/bin/bash"
  , "read -r cmd"
  , "read -r opt"
  , "read -r ver"
  , "src=$(cat)"
  , "printf 'ghc:%s:%s:%s\\n' \"$cmd\" \"$opt\" \"$ver\" >&\"$1\""
  , "printf 'stdout:%s:%s\\n' \"$cmd\" \"$src\""
  , "printf 'stderr:%s\\n' \"$opt\" >&2"
  ]

data Resp = Resp
  { respStatus :: Int
  , respHeaders :: [(HeaderName, ByteString)]
  , respBody :: LBS.ByteString
  }

requestWith :: HTTP.Manager -> (HTTP.Request -> HTTP.Request) -> String -> Method
            -> [(HeaderName, ByteString)] -> HTTP.RequestBody -> IO Resp
requestWith mgr modReq url meth hdrs body = do
  base <- HTTP.parseRequest url
  let req0 = base
        { HTTP.method = meth
        , HTTP.requestHeaders = hdrs
        , HTTP.requestBody = body
        , HTTP.redirectCount = 0
        , HTTP.responseTimeout = HTTP.responseTimeoutMicro 5000000
        }
      req = modReq req0
  resp <- HTTP.httpLbs req mgr
  return Resp
    { respStatus = statusCode (HTTP.responseStatus resp)
    , respHeaders = HTTP.responseHeaders resp
    , respBody = HTTP.responseBody resp
    }

request :: HTTP.Manager -> String -> Method -> [(HeaderName, ByteString)]
        -> HTTP.RequestBody -> IO Resp
request mgr = requestWith mgr id

tryRequest :: HTTP.Manager -> String -> IO (Maybe Resp)
tryRequest mgr url = do
  res <- try (request mgr url methodGet [] (HTTP.RequestBodyBS ""))
           :: IO (Either HTTP.HttpException Resp)
  return $ either (const Nothing) Just res

getBodyText :: Resp -> String
getBodyText = BS8.unpack . LBS.toStrict . respBody

decodeJSON :: forall a. J.FromJSON a => String -> Resp -> IO a
decodeJSON label r =
  case J.decode' (respBody r) of
    Just (v :: a) -> return v
    Nothing -> die (label ++ ": invalid JSON: " ++ take 200 (getBodyText r))

decodeSigned :: forall a. (J.FromJSON a, SigningBytes a)
             => String -> PublicKey -> Resp -> IO a
decodeSigned label expectedPkey r = do
  msg <- decodeJSON label r :: IO (Message a)
  assertEq (label ++ " pkey") expectedPkey (sesmsgPublicKey msg)
  assertTrue (label ++ " signature")
    (Sign.verify expectedPkey (signingBytes (sesmsgContent msg)) (sesmsgSignature msg))
  return (sesmsgContent msg)

assertEq :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEq label expected actual =
  if expected == actual
    then return ()
    else die (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)

assertTrue :: String -> Bool -> IO ()
assertTrue label ok =
  if ok then return () else die (label ++ ": failed")

assertStatus :: String -> Int -> Resp -> IO ()
assertStatus label expected r = assertEq (label ++ " status") expected (respStatus r)

assertContains :: String -> String -> Resp -> IO ()
assertContains label needle r =
  assertTrue (label ++ " body contains " ++ show needle) (needle `isInfixOf` getBodyText r)

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir act = do
  tmp <- getTemporaryDirectory
  (path, h) <- openTempFile tmp "play-haskell-worker-test"
  hClose h
  removeFile path
  createDirectory path
  act path `finally` removePathForcibly path

writeExecutable :: FilePath -> String -> IO ()
writeExecutable path content = do
  createDirectoryIfMissing True (takeDirectory path)
  writeFile path content
  setFileMode path 0o755

mkSecretKey :: Word8 -> SecretKey
mkSecretKey b =
  case Sign.readSecretKey (BS.replicate 32 b) of
    Just sk -> sk
    Nothing -> error "invalid test secret key"

secretHex :: Word8 -> String
secretHex b = hexEncode (BSS.toShort (BS.replicate 32 b))

pubKeyHex :: SecretKey -> String
pubKeyHex sk =
  case Sign.publicKey sk of
    Sign.PublicKey pk -> hexEncode pk

getFreePort :: IO Int
getFreePort = do
  sock <- socket AF_INET Stream defaultProtocol
  bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  addr <- getSocketName sock
  close sock
  case addr of
    SockAddrInet port _ -> return (fromIntegral port)
    _ -> die "getFreePort: unexpected socket address"

data Running = Running
  { runHandle :: ProcessHandle
  , runOutFile :: FilePath
  , runErrFile :: FilePath
  }

startProcess :: FilePath -> [String] -> FilePath -> FilePath -> FilePath -> IO Running
startProcess exe args workDir outFile errFile = do
  hOut <- openFile outFile WriteMode
  hErr <- openFile errFile WriteMode
  (_, _, _, ph) <- createProcess (proc exe args)
    { cwd = Just workDir
    , std_in = NoStream
    , std_out = UseHandle hOut
    , std_err = UseHandle hErr
    }
  hClose hOut
  hClose hErr
  return Running { runHandle = ph, runOutFile = outFile, runErrFile = errFile }

readLogs :: Running -> IO String
readLogs r = do
  out <- readFile (runOutFile r)
  err <- readFile (runErrFile r)
  return ("stdout:\n" ++ take 4000 out ++ "\nstderr:\n" ++ take 4000 err)

stopRunning :: Running -> IO ()
stopRunning r = do
  m <- getProcessExitCode (runHandle r)
  case m of
    Just _ -> return ()
    Nothing -> do
      terminateProcess (runHandle r)
      m' <- timeout 5000000 (waitForProcess (runHandle r))
      case m' of
        Just _ -> return ()
        Nothing -> do
          void (terminateProcess (runHandle r))
          void (timeout 5000000 (waitForProcess (runHandle r)))

waitForWorker :: HTTP.Manager -> String -> PublicKey -> Running -> IO ()
waitForWorker mgr base pkey running = loop (100 :: Int)
  where
    loop 0 = do
      logs <- readLogs running
      die ("worker did not become ready\n" ++ logs)
    loop n = do
      mExit <- getProcessExitCode (runHandle running)
      case mExit of
        Just ec -> do
          logs <- readLogs running
          die ("worker exited with " ++ show ec ++ "\n" ++ logs)
        Nothing -> do
          m <- tryRequest mgr (base ++ "/health")
          case m of
            Just r | respStatus r == 200 -> do
              _ <- decodeSigned "worker health" pkey r :: IO HealthResponse
              return ()
            _ -> threadDelay 100000 >> loop (n - 1)

postSigned :: HTTP.Manager -> String -> SecretKey -> RunRequest -> IO Resp
postSigned mgr url skey req =
  request mgr url methodPost [(hContentType, "application/json")]
    (HTTP.RequestBodyLBS (J.encode (signMessage skey req)))

assertJobResult :: String -> ExitCode -> Text -> Text -> Text -> RunResponse -> IO ()
assertJobResult label expectedEc expectedGhc expectedOut expectedErr = \case
  RunResponseErr err -> die (label ++ ": returned error " ++ show err)
  RunResponseOk ec ghcout sout serr timesecs -> do
    assertEq (label ++ " exit code") expectedEc ec
    assertEq (label ++ " ghcout") expectedGhc ghcout
    assertEq (label ++ " stdout") expectedOut sout
    assertEq (label ++ " stderr") expectedErr serr
    assertTrue (label ++ " timesecs") (timesecs >= 0)

runTests :: HTTP.Manager -> String -> SecretKey -> SecretKey -> PublicKey -> IO ()
runTests mgr base serverSkey untrustedSkey workerPkey = do
  rHealth <- request mgr (base ++ "/health") methodGet [] (HTTP.RequestBodyBS "")
  assertStatus "GET /health" 200 rHealth
  health <- decodeSigned "GET /health" workerPkey rHealth :: IO HealthResponse
  assertEq "health versions" [Version "9.8.4", Version "9.10.3"] (sort (hlresVersions health))
  assertEq "health ncaps" 1 (hlresCapabilities health)

  let req1 = RunRequest CRun "main = print 42" (Version "9.8.4") O1
  r1 <- postSigned mgr (base ++ "/job") serverSkey req1
  assertStatus "POST /job run" 200 r1
  res1 <- decodeSigned "POST /job run" workerPkey r1 :: IO RunResponse
  assertJobResult "run" ExitSuccess "ghc:run:-O1:9.8.4\n"
    "stdout:run:main = print 42\n" "stderr:-O1\n" res1

  let req2 = RunRequest CCore "x = 1" (Version "9.10.3") O2
  r2 <- postSigned mgr (base ++ "/job") serverSkey req2
  assertStatus "POST /job core" 200 r2
  res2 <- decodeSigned "POST /job core" workerPkey r2 :: IO RunResponse
  assertJobResult "core" ExitSuccess "ghc:core:-O2:9.10.3\n"
    "stdout:core:x = 1\n" "stderr:-O2\n" res2

  r3 <- postSigned mgr (base ++ "/job") untrustedSkey req1
  assertStatus "POST /job untrusted key" 401 r3
  assertContains "POST /job untrusted key" "Public key not in trusted list" r3

  let badMsg = Message
        { sesmsgSignature = Sign.sign untrustedSkey (signingBytes req1)
        , sesmsgPublicKey = Sign.publicKey serverSkey
        , sesmsgContent = req1 }
  r4 <- request mgr (base ++ "/job") methodPost [(hContentType, "application/json")]
          (HTTP.RequestBodyLBS (J.encode badMsg))
  assertStatus "POST /job bad signature" 400 r4
  assertContains "POST /job bad signature" "Invalid signature" r4

  r5 <- request mgr (base ++ "/job") methodPost [(hContentType, "application/json")]
          (HTTP.RequestBodyLBS "not json")
  assertStatus "POST /job invalid JSON" 400 r5
  assertContains "POST /job invalid JSON" "Invalid JSON" r5

  r6 <- request mgr (base ++ "/job") methodPost [(hContentType, "application/json")]
          (HTTP.RequestBodyBS (BS.replicate 1000001 97))
  assertStatus "POST /job too large" 413 r6
  assertContains "POST /job too large" "Program too large" r6

  r7 <- request mgr (base ++ "/job") methodGet [] (HTTP.RequestBodyBS "")
  assertStatus "GET /job" 404 r7
  assertContains "GET /job" "Path not found" r7
  r8 <- request mgr (base ++ "/health") methodPost [] (HTTP.RequestBodyBS "")
  assertStatus "POST /health" 404 r8
  r9 <- request mgr (base ++ "/unknown") methodGet [] (HTTP.RequestBodyBS "")
  assertStatus "GET /unknown" 404 r9

  r10 <- request mgr (base ++ "/health") methodGet [] (HTTP.RequestBodyBS "")
  assertStatus "GET /health after jobs" 200 r10
  health2 <- decodeSigned "GET /health after jobs" workerPkey r10 :: IO HealthResponse
  assertEq "health after jobs versions" (sort (hlresVersions health)) (sort (hlresVersions health2))

main :: IO ()
main = withTempDir $ \dir -> do
  workerExe <- findExecutable "play-haskell-worker"
                 >>= maybe (die "play-haskell-worker not found on PATH") return
  let serverSkey = mkSecretKey 1
      workerSkey = mkSecretKey 2
      untrustedSkey = mkSecretKey 3
      workerPkey = Sign.publicKey workerSkey

  createDirectoryIfMissing True (dir </> "bwrap-files" </> "builders")
  writeFile (dir </> "bwrap-files" </> "builders" </> "build-9.8.4.sh") ""
  writeFile (dir </> "bwrap-files" </> "builders" </> "build-9.10.3.sh") ""
  writeExecutable (dir </> "bwrap-files" </> "stage-1.sh") fakeStage1
  writeFile (dir </> "worker.key") (secretHex 2 ++ "\n")
  writeFile (dir </> "worker.trusted") (pubKeyHex serverSkey ++ "\n")

  port <- getFreePort
  mgr <- HTTP.newManager HTTP.defaultManagerSettings
  let base = "http://127.0.0.1:" ++ show port
  bracket
    (startProcess workerExe
      [ "--secretkey", dir </> "worker.key"
      , "--trustedkeys", dir </> "worker.trusted"
      , "--port", show port
      , "+RTS", "-N1", "-RTS"
      ] dir (dir </> "worker.out") (dir </> "worker.err"))
    stopRunning
    $ \worker -> do
      waitForWorker mgr base workerPkey worker
      runTests mgr base serverSkey untrustedSkey workerPkey
      putStrLn "Worker tests passed"
