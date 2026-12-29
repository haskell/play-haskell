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
import Data.Char (isAlphaNum)
import Data.List (isInfixOf)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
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

assertHeaderValue :: String -> HeaderName -> ByteString -> Resp -> IO ()
assertHeaderValue label name expected r =
  case lookup name (respHeaders r) of
    Nothing -> die (label ++ ": missing header " ++ show name)
    Just actual -> assertEq label expected actual

assertHeaderContains :: String -> HeaderName -> String -> Resp -> IO ()
assertHeaderContains label name needle r =
  case lookup name (respHeaders r) of
    Nothing -> die (label ++ ": missing header " ++ show name)
    Just actual -> assertTrue (label ++ " header " ++ show name)
                     (needle `isInfixOf` BS8.unpack actual)

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir act = do
  tmp <- getTemporaryDirectory
  (path, h) <- openTempFile tmp "play-haskell-server-test"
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

getFreePorts :: IO (Int, Int)
getFreePorts = do
  s1 <- socket AF_INET Stream defaultProtocol
  bind s1 (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  p1 <- boundPort s1
  s2 <- socket AF_INET Stream defaultProtocol
  bind s2 (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  p2 <- boundPort s2
  close s1
  close s2
  return (p1, p2)
  where
    boundPort sock = do
      addr <- getSocketName sock
      case addr of
        SockAddrInet port _ -> return (fromIntegral port)
        _ -> die "getFreePorts: unexpected socket address"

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

waitForServer :: HTTP.Manager -> String -> Running -> IO ()
waitForServer mgr base running = loop (100 :: Int)
  where
    loop 0 = do
      logs <- readLogs running
      die ("server did not become ready\n" ++ logs)
    loop n = do
      mExit <- getProcessExitCode (runHandle running)
      case mExit of
        Just ec -> do
          logs <- readLogs running
          die ("server exited with " ++ show ec ++ "\n" ++ logs)
        Nothing -> do
          m <- tryRequest mgr (base ++ "/versions")
          case m of
            Just r | respStatus r == 200
                   , Just vs <- (J.decode' (respBody r) :: Maybe [Version])
                   , Version "9.8.4" `elem` vs -> return ()
            _ -> threadDelay 100000 >> loop (n - 1)

runTests :: HTTP.Manager -> String -> IO ()
runTests mgr base = do
  rIndex <- request mgr (base ++ "/") methodGet [] (HTTP.RequestBodyBS "")
  assertStatus "GET /" 200 rIndex
  assertHeaderContains "GET /" "Content-Type" "text/html" rIndex
  assertContains "GET /" "Haskell Playground" rIndex

  rQuery <- request mgr (base ++ "/?code=main%20%3D%20print%2042&cp=ghc9.8.4&opt=O2")
              methodGet [] (HTTP.RequestBodyBS "")
  assertStatus "GET /?code" 200 rQuery
  assertContains "GET /?code" "main = print 42" rQuery
  assertContains "GET /?code" "\"9.8.4\"" rQuery
  assertContains "GET /?code" "\"O2\"" rQuery

  rForm <- request mgr (base ++ "/") methodPost
             [(hContentType, "application/x-www-form-urlencoded")]
             (HTTP.RequestBodyLBS "code=main+%3D+print+42")
  assertStatus "POST /" 200 rForm
  assertContains "POST /" "main = print 42" rForm

  rVersions <- request mgr (base ++ "/versions") methodGet [] (HTTP.RequestBodyBS "")
  assertStatus "GET /versions" 200 rVersions
  assertHeaderValue "GET /versions CORS" "Access-Control-Allow-Origin" "*" rVersions
  assertHeaderContains "GET /versions" "Content-Type" "text/json" rVersions
  versions <- decodeJSON "GET /versions" rVersions :: IO [Version]
  assertTrue "GET /versions has 9.8.4" (Version "9.8.4" `elem` versions)

  let code = "main = print 42" :: Text
      saveReq = J.object
        ["code" J..= code, "version" J..= ("9.8.4" :: Text), "opt" J..= ("O1" :: Text)]
  rSave <- request mgr (base ++ "/save") methodPost [(hContentType, "application/json")]
             (HTTP.RequestBodyLBS (J.encode saveReq))
  assertStatus "POST /save" 200 rSave
  assertHeaderContains "POST /save" "Content-Type" "text/plain" rSave
  let key = getBodyText rSave
  assertTrue "POST /save key length" (length key == 8)
  assertTrue "POST /save key alphabet" (all (\c -> isAlphaNum c && c < '\128') key)

  rRaw <- request mgr (base ++ "/saved/" ++ key ++ "/raw") methodGet [] (HTTP.RequestBodyBS "")
  assertStatus "GET /saved/:key/raw" 200 rRaw
  assertHeaderContains "GET /saved/:key/raw" "Content-Type" "text/plain" rRaw
  assertTrue "GET /saved/:key/raw Last-Modified"
    (isJust (lookup "Last-Modified" (respHeaders rRaw)))
  assertEq "GET /saved/:key/raw body" (T.unpack code) (getBodyText rRaw)

  rSaved <- request mgr (base ++ "/saved/" ++ key) methodGet [] (HTTP.RequestBodyBS "")
  assertStatus "GET /saved/:key" 200 rSaved
  assertHeaderContains "GET /saved/:key" "Content-Type" "text/html" rSaved
  assertContains "GET /saved/:key" "main = print 42" rSaved
  assertContains "GET /saved/:key" key rSaved

  rMissing <- request mgr (base ++ "/saved/missingkey/raw") methodGet [] (HTTP.RequestBodyBS "")
  assertStatus "GET /saved/missing/raw" 404 rMissing
  assertContains "GET /saved/missing/raw" "Save key not found" rMissing

  rBadSave <- request mgr (base ++ "/save") methodPost [(hContentType, "application/json")]
                (HTTP.RequestBodyLBS "not json")
  assertStatus "POST /save invalid JSON" 400 rBadSave
  assertContains "POST /save invalid JSON" "Invalid JSON" rBadSave

  let bigCode = T.replicate (128 * 1024 + 1) "a"
      bigSaveReq = J.object ["code" J..= bigCode]
  rBigSave <- request mgr (base ++ "/save") methodPost [(hContentType, "application/json")]
                (HTTP.RequestBodyLBS (J.encode bigSaveReq))
  assertStatus "POST /save too large" 400 rBigSave
  assertContains "POST /save too large" "File too large" rBigSave

  let submitReq = J.object
        [ "code" J..= code
        , "version" J..= ("9.8.4" :: Text)
        , "opt" J..= ("O1" :: Text)
        , "output" J..= ("run" :: Text)
        ]
  rSubmit <- request mgr (base ++ "/submit") methodPost [(hContentType, "application/json")]
               (HTTP.RequestBodyLBS (J.encode submitReq))
  assertStatus "POST /submit" 200 rSubmit
  assertHeaderValue "POST /submit CORS" "Access-Control-Allow-Origin" "*" rSubmit
  res <- decodeJSON "POST /submit" rSubmit :: IO RunResponse
  case res of
    RunResponseErr err -> die ("POST /submit returned error " ++ show err)
    RunResponseOk ec ghcout sout serr timesecs -> do
      assertEq "POST /submit exit code" ExitSuccess ec
      assertEq "POST /submit ghcout" "ghc:run:-O1:9.8.4\n" ghcout
      assertEq "POST /submit stdout" "stdout:run:main = print 42\n" sout
      assertEq "POST /submit stderr" "stderr:-O1\n" serr
      assertTrue "POST /submit timesecs" (timesecs >= 0)

  rBadSubmit <- request mgr (base ++ "/submit") methodPost [(hContentType, "application/json")]
                  (HTTP.RequestBodyLBS "not json")
  assertStatus "POST /submit invalid JSON" 400 rBadSubmit
  assertContains "POST /submit invalid JSON" "Invalid JSON" rBadSubmit

  rOpt <- request mgr (base ++ "/submit") "OPTIONS"
            [ ("Access-Control-Request-Method", "POST")
            , ("Access-Control-Request-Headers", "content-type") ]
            (HTTP.RequestBodyBS "")
  assertStatus "OPTIONS /submit" 200 rOpt
  assertHeaderValue "OPTIONS /submit CORS" "Access-Control-Allow-Origin" "*" rOpt
  assertHeaderValue "OPTIONS /submit methods" "Access-Control-Allow-Methods" "POST, OPTIONS" rOpt
  assertHeaderValue "OPTIONS /submit headers" "Access-Control-Allow-Headers" "content-type" rOpt
  assertHeaderValue "OPTIONS /submit max age" "Access-Control-Max-Age" "86400" rOpt

  rOptNo <- request mgr (base ++ "/submit") "OPTIONS" [] (HTTP.RequestBodyBS "")
  assertStatus "OPTIONS /submit missing method" 400 rOptNo
  rOptBad <- request mgr (base ++ "/submit") "OPTIONS"
               [("Access-Control-Request-Method", "PUT")] (HTTP.RequestBodyBS "")
  assertStatus "OPTIONS /submit disallowed method" 403 rOptBad

  rAdmin <- request mgr (base ++ "/admin") methodGet [] (HTTP.RequestBodyBS "")
  assertStatus "GET /admin unauthenticated" 401 rAdmin
  assertHeaderContains "GET /admin unauthenticated" "WWW-Authenticate"
    "Basic realm=\"admin\"" rAdmin
  rAdminOk <- requestWith mgr (HTTP.applyBasicAuth "admin" "testpass")
                (base ++ "/admin") methodGet [] (HTTP.RequestBodyBS "")
  assertStatus "GET /admin authenticated" 200 rAdminOk
  assertHeaderContains "GET /admin authenticated" "Content-Type" "text/html" rAdminOk
  assertContains "GET /admin authenticated" "Haskell playground admin dashboard" rAdminOk
  rAdminBad <- requestWith mgr (HTTP.applyBasicAuth "admin" "wrong")
                 (base ++ "/admin") methodGet [] (HTTP.RequestBodyBS "")
  assertStatus "GET /admin wrong password" 401 rAdminBad

  rPlay <- request mgr (base ++ "/play") methodGet [] (HTTP.RequestBodyBS "")
  assertStatus "GET /play" 301 rPlay
  assertHeaderValue "GET /play Location" "Location" "/" rPlay
  rPaste <- request mgr (base ++ "/play/paste/abc123") methodGet [] (HTTP.RequestBodyBS "")
  assertStatus "GET /play/paste/:key" 301 rPaste
  assertHeaderValue "GET /play/paste/:key Location" "Location" "/saved/abc123" rPaste
  rPasteRaw <- request mgr (base ++ "/play/paste/abc123/raw") methodGet [] (HTTP.RequestBodyBS "")
  assertStatus "GET /play/paste/:key/raw" 301 rPasteRaw
  assertHeaderValue "GET /play/paste/:key/raw Location" "Location" "/saved/abc123" rPasteRaw
  rNotFound <- request mgr (base ++ "/nope") methodGet [] (HTTP.RequestBodyBS "")
  assertStatus "GET /nope" 404 rNotFound
  assertContains "GET /nope" "Page not found" rNotFound
  rWrongMethod <- request mgr (base ++ "/versions") methodPost [] (HTTP.RequestBodyBS "")
  assertStatus "POST /versions" 404 rWrongMethod

main :: IO ()
main = withTempDir $ \dir -> do
  serverExe <- findExecutable "play-haskell-server"
                 >>= maybe (die "play-haskell-server not found on PATH") return
  workerExe <- findExecutable "play-haskell-worker"
                 >>= maybe (die "play-haskell-worker not found on PATH") return
  srcDir <- do
    here <- doesFileExist "play.mustache"
    return (if here then "." else "play-haskell-server")
  copyFile (srcDir </> "play.mustache") (dir </> "play.mustache")
  createDirectoryIfMissing True (dir </> "static" </> "ace-builds" </> "src-min-noconflict")
  copyFile (srcDir </> "static" </> "admin_dashboard.html")
           (dir </> "static" </> "admin_dashboard.html")
  createDirectoryIfMissing True (dir </> "bwrap-files" </> "builders")
  writeFile (dir </> "bwrap-files" </> "builders" </> "build-9.8.4.sh") ""
  writeExecutable (dir </> "bwrap-files" </> "stage-1.sh") fakeStage1

  let serverSkey = mkSecretKey 1
      workerSkey = mkSecretKey 2
      workerPkey = Sign.publicKey workerSkey
  writeFile (dir </> "server.key") (secretHex 1 ++ "\n")
  writeFile (dir </> "worker.key") (secretHex 2 ++ "\n")
  writeFile (dir </> "worker.trusted") (pubKeyHex serverSkey ++ "\n")
  writeFile (dir </> "server.admin") "testpass\n"

  (workerPort, serverPort) <- getFreePorts
  writeFile (dir </> "server.preload")
    ("http://127.0.0.1:" ++ show workerPort ++ " " ++ pubKeyHex workerSkey ++ "\n")

  mgr <- HTTP.newManager HTTP.defaultManagerSettings
  let workerBase = "http://127.0.0.1:" ++ show workerPort
      serverBase = "http://127.0.0.1:" ++ show serverPort
  bracket
    (startProcess workerExe
      [ "--secretkey", dir </> "worker.key"
      , "--trustedkeys", dir </> "worker.trusted"
      , "--port", show workerPort
      , "+RTS", "-N1", "-RTS"
      ] dir (dir </> "worker.out") (dir </> "worker.err"))
    stopRunning
    $ \worker -> do
      waitForWorker mgr workerBase workerPkey worker
      bracket
        (startProcess serverExe
          [ "--secretkey", dir </> "server.key"
          , "--adminpassfile", dir </> "server.admin"
          , "--dbdir", dir
          , "--port", show serverPort
          , "--preloadworkers", dir </> "server.preload"
          ] dir (dir </> "server.out") (dir </> "server.err"))
        stopRunning
        $ \server -> do
          waitForServer mgr serverBase server
          runTests mgr serverBase
          putStrLn "Server tests passed"
