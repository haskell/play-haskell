{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Main where

import Control.Monad (unless)
import qualified Data.Aeson as J
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Short as BSS
import Data.Char (toUpper)
import Data.List (foldl', intercalate)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word8)
import System.Exit (ExitCode(..), die)
import Test.QuickCheck

import PlayHaskellTypes
import PlayHaskellTypes.Sign (SecretKey, Signature)
import qualified PlayHaskellTypes.Sign as Sign
import PlayHaskellTypes.Statistics.Stats
import Snap.Server.Utils.Hex


testSecretKey :: Word8 -> SecretKey
testSecretKey b =
  case Sign.readSecretKey (BS.replicate 32 b) of
    Just sk -> sk
    Nothing -> error "invalid test secret key"

genCommand :: Gen Command
genCommand = elements [CRun, CCore, CAsm]

genOptimisation :: Gen Optimisation
genOptimisation = elements [O0, O1, O2]

genText :: Gen Text
genText = T.pack <$> listOf (elements (['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9'] ++ " .\n\t\"\\"))

genVersion :: Gen Version
genVersion = Version <$> genText

genRunError :: Gen RunError
genRunError = elements [RETimeOut, REBackend]

genExitCode :: Gen ExitCode
genExitCode = oneof [pure ExitSuccess, ExitFailure <$> choose (1, 255)]

genRunRequest :: Gen RunRequest
genRunRequest =
  RunRequest <$> genCommand <*> genText <*> genVersion <*> genOptimisation

genRunResponse :: Gen RunResponse
genRunResponse = oneof
  [ RunResponseErr <$> genRunError
  , RunResponseOk <$> genExitCode <*> genText <*> genText <*> genText <*> choose (0, 1000)
  ]

genHealthResponse :: Gen HealthResponse
genHealthResponse =
  HealthResponse <$> listOf genVersion <*> choose (0, 64)

genByteString :: Gen ByteString
genByteString = BS.pack <$> listOf arbitrary

genBytes32 :: Gen ByteString
genBytes32 = BS.pack <$> vectorOf 32 arbitrary

genVersionNumbers :: Gen [Int]
genVersionNumbers = listOf1 (choose (0, 1000))

genStatsValues :: Gen [Double]
genStatsValues = do
  n <- choose (2, 100)
  vectorOf n (choose (-1000, 1000))

genHistInput :: Gen (Double, Double, Int, [Double])
genHistInput = do
  lo <- choose (-100, 100)
  width <- choose (0.01, 100)
  nbins <- choose (1, 20)
  xs <- listOf (choose (lo - width, lo + 2 * width))
  return (lo, lo + width, nbins, xs)


roundTripValue :: forall a. (J.ToJSON a, J.FromJSON a) => a -> Bool
roundTripValue x =
  fmap J.toJSON (J.decode' (J.encode x) :: Maybe a) == Just (J.toJSON x)

prop_json_command :: Property
prop_json_command = forAll genCommand roundTripValue

prop_json_optimisation :: Property
prop_json_optimisation = forAll genOptimisation roundTripValue

prop_json_version :: Property
prop_json_version = forAll genVersion roundTripValue

prop_json_runError :: Property
prop_json_runError = forAll genRunError roundTripValue

prop_json_runRequest :: Property
prop_json_runRequest = forAll genRunRequest roundTripValue

prop_json_runResponse :: Property
prop_json_runResponse = forAll genRunResponse roundTripValue

prop_json_healthResponse :: Property
prop_json_healthResponse = forAll genHealthResponse roundTripValue

prop_json_publicKey :: Property
prop_json_publicKey = forAll genBytes32 $ \bs ->
  case Sign.readPublicKey bs of
    Nothing -> False
    Just pk -> J.decode' (J.encode pk) == Just pk

prop_publicKeyLength :: Property
prop_publicKeyLength = forAll genByteString $ \bs ->
  isJust (Sign.readPublicKey bs) == (BS.length bs == 32)

prop_json_signature :: Property
prop_json_signature = forAll genByteString $ \bs ->
  let sig = Sign.sign (testSecretKey 1) bs
  in fmap J.toJSON (J.decode' (J.encode sig) :: Maybe Signature) == Just (J.toJSON sig)

prop_json_message :: Property
prop_json_message = forAll genRunRequest $ \req ->
  let msg = signMessage (testSecretKey 1) req
  in fmap J.toJSON (J.decode' (J.encode msg) :: Maybe (Message RunRequest)) == Just (J.toJSON msg)

prop_sign :: Property
prop_sign = forAll genByteString $ \msg ->
  let sk = testSecretKey 1
      pk = Sign.publicKey sk
      sig = Sign.sign sk msg
  in Sign.verify pk msg sig
     && not (Sign.verify pk (msg <> BS.singleton 0) sig)
     && not (Sign.verify (Sign.publicKey (testSecretKey 2)) msg sig)

prop_signMessage :: Property
prop_signMessage = forAll genRunRequest $ \req ->
  let sk = testSecretKey 1
      msg = signMessage sk req
  in sesmsgPublicKey msg == Sign.publicKey sk
     && Sign.verify (Sign.publicKey sk) (signingBytes req) (sesmsgSignature msg)

prop_versionOrder :: Property
prop_versionOrder = forAll genVersionNumbers $ \xs -> forAll genVersionNumbers $ \ys ->
  let render = Version . T.pack . intercalate "." . map show
  in compare (render xs) (render ys) == compare xs ys

prop_hexRoundtrip :: Property
prop_hexRoundtrip = forAll (listOf arbitrary :: Gen [Word8]) $ \bytes ->
  let sbs = BSS.pack bytes
      hex = hexEncode sbs
  in hexDecode hex == Just sbs
     && hexDecodeBS hex == Just (BSS.fromShort sbs)
     && hexDecode (map toUpper hex) == Just sbs

prop_stats :: Property
prop_stats = forAll genStatsValues $ \xs ->
  let s = foldMap statsSingleton xs
      n = length xs
      mean = sum xs / fromIntegral n
      stddev = sqrt (sum [(x - mean) * (x - mean) | x <- xs] / fromIntegral (n - 1))
      tol = 1e-6 * max 1 (maximum (map abs xs))
      close a b = abs (a - b) <= tol
  in statsCount s == n
     && close (statsMean s) mean
     && close (statsStddev s) stddev
     && statsMin s == Just (minimum xs)
     && statsMax s == Just (maximum xs)

prop_histogram :: Property
prop_histogram = forAll genHistInput $ \(lo, hi, nbins, xs) ->
  let h = foldl' (flip histAdd) (histEmpty lo hi nbins) xs
      (lo', hi', below, bins, above) = histFreeze h
      inRange x = x >= lo && x <= hi
      binOf x = min (nbins - 1) (max 0 (floor ((x - lo) / (hi - lo) * fromIntegral nbins)))
      addAt i acc = [if j == i then c + 1 else c | (j, c) <- zip [0..] acc]
      modelBins = foldl' (\acc x -> if inRange x then addAt (binOf x) acc else acc) (replicate nbins 0) xs
      belowVals = filter (< lo) xs
      aboveVals = filter (> hi) xs
  in lo' == lo
     && hi' == hi
     && length bins == nbins
     && bins == modelBins
     && statsCount below == length belowVals
     && statsCount above == length aboveVals
     && statsMin below == (if null belowVals then Nothing else Just (minimum belowVals))
     && statsMax above == (if null aboveVals then Nothing else Just (maximum aboveVals))
     && statsCount below + sum bins + statsCount above == length xs


assertEq :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEq testName expected actual =
  if expected == actual
    then return ()
    else die (testName ++ ": expected " ++ show expected ++ ", got " ++ show actual)

assertTrue :: String -> Bool -> IO ()
assertTrue testName ok =
  if ok then return () else die (testName ++ ": failed")

assertNothing :: Show a => String -> Maybe a -> IO ()
assertNothing testName m =
  case m of
    Nothing -> return ()
    Just v -> die (testName ++ ": expected Nothing, got " ++ show v)

unitTests :: IO ()
unitTests = do
  assertEq "Command JSON run" (J.String "run") (J.toJSON CRun)
  assertEq "Command JSON core" (J.String "core") (J.toJSON CCore)
  assertEq "Command JSON asm" (J.String "asm") (J.toJSON CAsm)
  assertEq "Optimisation JSON O0" (J.String "O0") (J.toJSON O0)
  assertEq "Optimisation JSON O1" (J.String "O1") (J.toJSON O1)
  assertEq "Optimisation JSON O2" (J.String "O2") (J.toJSON O2)
  assertEq "RunError JSON timeout" (J.String "timeout") (J.toJSON RETimeOut)
  assertEq "RunError JSON backend" (J.String "backend") (J.toJSON REBackend)
  assertEq "RunRequest JSON"
    (J.object ["cmd" J..= ("run" :: Text)
              ,"src" J..= ("main = print 42" :: Text)
              ,"ver" J..= ("9.8.4" :: Text)
              ,"opt" J..= ("O1" :: Text)])
    (J.toJSON (RunRequest CRun "main = print 42" (Version "9.8.4") O1))
  assertEq "RunResponseOk JSON"
    (J.object ["ec" J..= (0 :: Int)
              ,"ghcout" J..= ("warn" :: Text)
              ,"sout" J..= ("out" :: Text)
              ,"serr" J..= ("err" :: Text)
              ,"timesecs" J..= (1.5 :: Double)])
    (J.toJSON (RunResponseOk ExitSuccess "warn" "out" "err" 1.5))
  assertEq "RunResponseErr JSON"
    (J.object ["err" J..= ("timeout" :: Text)])
    (J.toJSON (RunResponseErr RETimeOut))
  assertEq "HealthResponse JSON"
    (J.object ["versions" J..= (["9.8.4", "9.10.3"] :: [Text]), "ncaps" J..= (2 :: Int)])
    (J.toJSON (HealthResponse [Version "9.8.4", Version "9.10.3"] 2))
  let sk = testSecretKey 1
      msg = signMessage sk (RunRequest CRun "x" (Version "1") O0)
  assertEq "Message JSON"
    (J.object ["sig" J..= sesmsgSignature msg
              ,"pkey" J..= sesmsgPublicKey msg
              ,"con" J..= sesmsgContent msg])
    (J.toJSON msg)
  assertNothing "invalid Command JSON" (J.decode' "\"bogus\"" :: Maybe Command)
  assertNothing "invalid Optimisation JSON" (J.decode' "\"O3\"" :: Maybe Optimisation)
  assertEq "invalid RunError JSON" (Nothing :: Maybe RunError) (J.decode' "\"other\"")
  assertNothing "invalid RunRequest JSON" (J.decode' "{}" :: Maybe RunRequest)
  assertNothing "invalid RunResponse JSON" (J.decode' "{}" :: Maybe RunResponse)
  assertNothing "invalid HealthResponse JSON" (J.decode' "{}" :: Maybe HealthResponse)
  assertEq "version 9.10 > 9.2" GT (compare (Version "9.10.1") (Version "9.2.5"))
  assertEq "version 8.10 < 9.2" LT (compare (Version "8.10.7") (Version "9.2.4"))
  assertEq "version 9.6.0.20230210 > 9.6.0" GT (compare (Version "9.6.0.20230210") (Version "9.6.0"))
  assertEq "version 9.2 < 9.2.0" LT (compare (Version "9.2") (Version "9.2.0"))
  assertEq "version equal" EQ (compare (Version "9.8.4") (Version "9.8.4"))
  assertEq "hex empty" (Just BSS.empty) (hexDecode "")
  assertEq "hex odd length" Nothing (hexDecode "0")
  assertEq "hex invalid digit" Nothing (hexDecode "zz")
  assertEq "hex mixed case" (Just (BSS.pack [0xab])) (hexDecode "aB")
  let s1 = statsSingleton (3 :: Double)
  assertEq "stats singleton count" 1 (statsCount s1)
  assertEq "stats singleton mean" 3 (statsMean s1)
  assertTrue "stats singleton stddev" (statsStddev s1 == 0)
  assertEq "stats singleton min" (Just 3) (statsMin s1)
  assertEq "stats singleton max" (Just 3) (statsMax s1)
  let s0 = mempty :: Stats Double
  assertEq "stats empty count" 0 (statsCount s0)
  assertEq "stats empty min" Nothing (statsMin s0)
  assertEq "stats empty max" Nothing (statsMax s0)
  assertEq "stats empty pretty" "<no data>" (prettyStats s0)
  let h = foldl' (flip histAdd) (histEmpty (0 :: Double) 10 5) [0, 5, 10]
      (hlo, hhi, hbelow, hbins, habove) = histFreeze h
  assertEq "hist lo" 0 hlo
  assertEq "hist hi" 10 hhi
  assertEq "hist bins" [1, 0, 1, 0, 1] hbins
  assertEq "hist below count" 0 (statsCount hbelow)
  assertEq "hist above count" 0 (statsCount habove)
  let hOut = foldl' (flip histAdd) (histEmpty (0 :: Double) 10 5) [-1, 11]
      (_, _, hbelow2, hbins2, habove2) = histFreeze hOut
  assertEq "hist out bins" [0, 0, 0, 0, 0] hbins2
  assertEq "hist out below" 1 (statsCount hbelow2)
  assertEq "hist out above" 1 (statsCount habove2)

properties :: [(String, Property)]
properties =
  [ ("json command", prop_json_command)
  , ("json optimisation", prop_json_optimisation)
  , ("json version", prop_json_version)
  , ("json runError", prop_json_runError)
  , ("json runRequest", prop_json_runRequest)
  , ("json runResponse", prop_json_runResponse)
  , ("json healthResponse", prop_json_healthResponse)
  , ("json publicKey", prop_json_publicKey)
  , ("publicKey length", prop_publicKeyLength)
  , ("json signature", prop_json_signature)
  , ("json message", prop_json_message)
  , ("sign/verify", prop_sign)
  , ("signMessage", prop_signMessage)
  , ("version ordering", prop_versionOrder)
  , ("hex roundtrip", prop_hexRoundtrip)
  , ("stats", prop_stats)
  , ("histogram", prop_histogram)
  ]

main :: IO ()
main = do
  ok <- allM (\(name, prop) -> do
                putStr (name ++ ": ")
                isSuccess <$> quickCheckResult prop) properties
  unless ok $ die "some properties failed"
  unitTests
  putStrLn "All tests passed"
  where
    allM f = fmap and . mapM f
