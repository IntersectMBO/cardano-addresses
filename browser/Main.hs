{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Unified WASM executable for cardano-addresses browser operations.
-- Reads JSON with a "cmd" field from stdin, dispatches to the
-- appropriate handler, writes JSON to stdout.
module Main (main) where

import Prelude

import Cardano.Address
    ( Address, base58, bech32, unsafeMkAddress )
import Cardano.Address.Crypto.Wallet
    ( unXSignature, xsignature )
import Cardano.Address.Derivation
    ( XPrv
    , XPub
    , indexFromWord32
    , sign
    , toXPub
    , verify
    , wholeDomainIndex
    , xprvFromBytes
    , xprvToBytes
    , xpubFromBytes
    , xpubToBytes
    )
import Cardano.Address.Style.Shelley
    ( Credential (..), Role (..) )
import Cardano.Mnemonic
    ( MkSomeMnemonicError (..), mkSomeMnemonic )
import Codec.Binary.Encoding
    ( AbstractEncoding (..)
    , detectEncoding
    , fromBase16
    , fromBase58
    )
import Control.Monad
    ( unless )
import Data.Char
    ( isDigit )
import Data.Maybe
    ( fromMaybe )
import Options.Applicative.Derivation
    ( derivationIndexFromString, firstHardened, indexToInteger )
import System.Exit
    ( exitFailure )
import Text.Read
    ( readMaybe )

import qualified Cardano.Address as CA
import qualified Cardano.Address.Style.Byron as Byron
import qualified Cardano.Address.Style.Icarus as Icarus
import qualified Cardano.Address.Style.Shelley as Shelley
import qualified Data.Aeson as Json
import qualified Data.Aeson.Encode.Pretty as Json
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy.Char8 as BL8
import qualified Data.Text as T
import qualified Data.Text.Encoding as T

main :: IO ()
main = do
    raw <- BS.getContents
    case Json.eitherDecodeStrict' raw of
        Left err -> die' ("JSON parse error: " <> err)
        Right obj -> dispatch obj

dispatch :: Json.Object -> IO ()
dispatch obj = case lookupText "cmd" obj of
    Just "inspect" -> cmdInspect obj
    Just "derive" -> cmdDerive obj
    Just "make-address" -> cmdMakeAddress obj
    Just "sign" -> cmdSign obj
    Just "verify" -> cmdVerify obj
    Just "bootstrap-address" -> cmdBootstrapAddress obj
    Just other -> die' ("Unknown command: " <> T.unpack other)
    Nothing -> die' "Missing \"cmd\" field"

------------------------------------------------------------------------
-- inspect
------------------------------------------------------------------------

cmdInspect :: Json.Object -> IO ()
cmdInspect obj = do
    addr <- requireText "address" obj
    let raw = T.encodeUtf8 addr
    let txt = T.unpack addr
    case detectEncoding txt of
        Nothing ->
            die' "Cannot detect address encoding"
        Just EBase16 ->
            case fromBase16 raw of
                Right bytes -> inspect bytes
                Left _ -> die' "Invalid hex encoding"
        Just (EBech32 _) ->
            case CA.fromBech32 addr of
                Just decoded -> inspect (CA.unAddress decoded)
                Nothing -> die'
                    "Invalid human-readable prefix. The address prefix must \
                    \match its type and network tag."
        Just EBase58 ->
            case fromBase58 raw of
                Right bytes -> inspect bytes
                Left e -> die' e
  where
    inspect bytes =
        case Shelley.eitherInspectAddress Nothing (unsafeMkAddress bytes) of
            Right json ->
                BL8.putStrLn (Json.encodePretty json)
            Left e -> die' (show e)

------------------------------------------------------------------------
-- derive
------------------------------------------------------------------------

cmdDerive :: Json.Object -> IO ()
cmdDerive obj = do
    mnemonicText <- requireText "mnemonic" obj
    let pathText = lookupText "path" obj

    -- Parse mnemonic
    let wrds = T.words mnemonicText
    someMnemonic <- case mkSomeMnemonic @'[9, 12, 15, 18, 21, 24] wrds of
        Left (MkSomeMnemonicError e) -> die' e
        Right mw -> pure mw

    -- Generate Shelley root key (empty passphrase)
    let rootK = Shelley.getKey
            (Shelley.genMasterKeyFromMnemonic someMnemonic mempty)

    case pathText of
        Nothing -> outputKeys
            [ ("root_xsk", xprvToBytes rootK)
            , ("root_xvk", xpubToBytes (toXPub rootK))
            ]
        Just path -> deriveAlongPath rootK path

deriveAlongPath :: XPrv -> T.Text -> IO ()
deriveAlongPath rootK path = do
    segments <- parseDerivationPath path
    case segments of
        -- Full CIP-1852: purpose/coin_type/account/role/index
        [purpose, coinType, account, role, index] -> do
            validateShelleyPrefix purpose coinType
            validateHardenedIndex "account" account
            validateSoftIndex "role" role
            validateSoftIndex "address index" index
            role' <- parseRole role
            let Just accountIx = indexFromWord32 (fromIntegral account)
                Just addrIx = indexFromWord32 (fromIntegral index)
                rootShelley = Shelley.liftXPrv rootK
                acctK = Shelley.deriveAccountPrivateKey rootShelley accountIx
                addrK = Shelley.deriveAddressPrivateKey acctK role' addrIx
                stakeK = Shelley.deriveDelegationPrivateKey acctK
            outputKeys
                [ ("root_xsk", xprvToBytes rootK)
                , ("root_xvk", xpubToBytes (toXPub rootK))
                , ("acct_xsk", xprvToBytes (Shelley.getKey acctK))
                , ("acct_xvk", xpubToBytes (toXPub (Shelley.getKey acctK)))
                , ("addr_xsk", xprvToBytes (Shelley.getKey addrK))
                , ("addr_xvk", xpubToBytes (toXPub (Shelley.getKey addrK)))
                , ("stake_xsk", xprvToBytes (Shelley.getKey stakeK))
                , ("stake_xvk", xpubToBytes (toXPub (Shelley.getKey stakeK)))
                ]

        -- Account only: purpose/coin_type/account
        [purpose, coinType, account] -> do
            validateShelleyPrefix purpose coinType
            validateHardenedIndex "account" account
            let Just accountIx = indexFromWord32 (fromIntegral account)
                rootShelley = Shelley.liftXPrv rootK
                acctK = Shelley.deriveAccountPrivateKey rootShelley accountIx
            outputKeys
                [ ("root_xsk", xprvToBytes rootK)
                , ("root_xvk", xpubToBytes (toXPub rootK))
                , ("acct_xsk", xprvToBytes (Shelley.getKey acctK))
                , ("acct_xvk", xpubToBytes (toXPub (Shelley.getKey acctK)))
                ]

        _ -> die' ("Unsupported path format: " <> T.unpack path)

parseDerivationPath :: T.Text -> IO [Integer]
parseDerivationPath path = mapM parseDerivationSegment segments
  where
    path' = fromMaybe path (T.stripPrefix "m/" path)
    segments = T.splitOn "/" path'

parseDerivationSegment :: T.Text -> IO Integer
parseDerivationSegment segment =
    case derivationIndexFromString (T.unpack segment) of
        Left e -> die' ("Invalid derivation path: " <> e)
        Right ix -> pure (indexToInteger ix)

validateShelleyPrefix :: Integer -> Integer -> IO ()
validateShelleyPrefix purpose coinType =
    unless (purpose == shelleyPurpose && coinType == shelleyCoinType) $
        die' "Unsupported derivation path. Expected purpose 1852H and coin type 1815H."
  where
    shelleyPurpose = firstHardenedInteger + 1852
    shelleyCoinType = firstHardenedInteger + 1815

validateHardenedIndex :: String -> Integer -> IO ()
validateHardenedIndex name ix =
    unless (ix >= firstHardenedInteger) $
        die' (name <> " index must be hardened.")

validateSoftIndex :: String -> Integer -> IO ()
validateSoftIndex name ix =
    unless (ix >= 0 && ix < firstHardenedInteger) $
        die' (name <> " index must be soft.")

firstHardenedInteger :: Integer
firstHardenedInteger = indexToInteger firstHardened

------------------------------------------------------------------------
-- make-address
------------------------------------------------------------------------

cmdMakeAddress :: Json.Object -> IO ()
cmdMakeAddress obj = do
    addrType <- requireText "type" obj
    networkText <- requireText "network" obj
    network <- parseNetwork networkText

    case addrType of
        "enterprise" -> do
            paymentKeyHex <- requireText "payment_key" obj
            paymentXPub <- parseXPub paymentKeyHex
            let addr = Shelley.paymentAddress network
                    (PaymentFromExtendedKey (Shelley.liftXPub paymentXPub))
            outputAddress addr

        "base" -> do
            paymentKeyHex <- requireText "payment_key" obj
            stakeKeyHex <- requireText "stake_key" obj
            paymentXPub <- parseXPub paymentKeyHex
            stakeXPub <- parseXPub stakeKeyHex
            let addr = Shelley.delegationAddress network
                    (PaymentFromExtendedKey (Shelley.liftXPub paymentXPub))
                    (DelegationFromExtendedKey (Shelley.liftXPub stakeXPub))
            outputAddress addr

        "reward" -> do
            stakeKeyHex <- requireText "stake_key" obj
            stakeXPub <- parseXPub stakeKeyHex
            case Shelley.stakeAddress network
                    (DelegationFromExtendedKey (Shelley.liftXPub stakeXPub)) of
                Right addr -> outputAddress addr
                Left e -> die' (show e)

        other -> die' ("Unknown address type: " <> T.unpack other)

outputAddress :: Address -> IO ()
outputAddress addr = BL8.putStrLn . Json.encodePretty . Json.Object $
    KM.fromList
        [ ("address_bech32", Json.String (bech32 addr))
        ]

parseNetwork
    :: T.Text
    -> IO (CA.NetworkDiscriminant Shelley.Shelley)
parseNetwork = \case
    "mainnet" -> pure Shelley.shelleyMainnet
    "testnet" -> pure Shelley.shelleyTestnet
    other -> case readMaybe (T.unpack other) >>= either (const Nothing) Just . Shelley.mkNetworkDiscriminant of
        Just n -> pure n
        Nothing -> die' ("Invalid network: " <> T.unpack other)

parseXPub :: T.Text -> IO XPub
parseXPub hex = do
    let bs = decodeHex hex
    case xpubFromBytes bs of
        Just xpub -> pure xpub
        Nothing -> die' "Invalid xpub bytes (expected 64 bytes)"

------------------------------------------------------------------------
-- sign / verify
------------------------------------------------------------------------

cmdSign :: Json.Object -> IO ()
cmdSign obj = do
    keyHex <- requireText "key" obj
    messageHex <- requireText "message" obj
    let keyBytes = decodeHex keyHex
        msgBytes = decodeHex messageHex
    xprv <- case xprvFromBytes keyBytes of
        Just k -> pure k
        Nothing -> die' "Invalid signing key (expected 96 bytes xprv)"
    let sig = sign xprv msgBytes
        vk = toXPub xprv
    outputKeys
        [ ("signature", unXSignature sig)
        , ("verification_key", xpubToBytes vk)
        ]

cmdVerify :: Json.Object -> IO ()
cmdVerify obj = do
    keyHex <- requireText "key" obj
    messageHex <- requireText "message" obj
    signatureHex <- requireText "signature" obj
    let keyBytes = decodeHex keyHex
        msgBytes = decodeHex messageHex
        sigBytes = decodeHex signatureHex
    xpub <- case xpubFromBytes keyBytes of
        Just k -> pure k
        Nothing -> die' "Invalid verification key (expected 64 bytes xpub)"
    sig <- case xsignature sigBytes of
        Right s -> pure s
        Left e -> die' ("Invalid signature: " <> e)
    let result = verify xpub msgBytes sig
    BL8.putStrLn . Json.encodePretty . Json.Object $
        KM.fromList [("valid", Json.Bool result)]

------------------------------------------------------------------------
-- bootstrap-address (Byron / Icarus)
------------------------------------------------------------------------

cmdBootstrapAddress :: Json.Object -> IO ()
cmdBootstrapAddress obj = do
    style <- requireText "style" obj
    protocolMagic <- requireInt "protocol_magic" obj
    validateProtocolMagic protocolMagic
    case style of
        "icarus-from-mnemonic" -> do
            mnemonicText <- requireText "mnemonic" obj
            accountIndex <- requireInt "account_index" obj
            roleIndex <- requireInt "role" obj
            addressIndex <- requireInt "address_index" obj
            bootstrapIcarusFromMnemonic protocolMagic mnemonicText accountIndex roleIndex addressIndex
        "byron-from-mnemonic" -> do
            mnemonicText <- requireText "mnemonic" obj
            accountIndex <- requireInt "account_index" obj
            addressIndex <- requireInt "address_index" obj
            bootstrapByronFromMnemonic protocolMagic mnemonicText accountIndex addressIndex
        "icarus" -> do
            xpubHex <- requireText "xpub" obj
            bootstrapIcarusFromXPub protocolMagic xpubHex
        "byron" -> do
            xpubHex <- requireText "xpub" obj
            rootXPubHex <- requireText "root_xpub" obj
            derivationPath <- requireText "derivation_path" obj
            bootstrapByronFromXPub protocolMagic xpubHex rootXPubHex derivationPath
        other -> die' ("Unknown bootstrap style: " <> T.unpack other)

bootstrapIcarusFromMnemonic :: Int -> T.Text -> Int -> Int -> Int -> IO ()
bootstrapIcarusFromMnemonic protocolMagic mnemonicText accountIndex roleIndex addressIndex = do
    let wrds = T.words mnemonicText
    someMnemonic <- case mkSomeMnemonic @'[9, 12, 15, 18, 21, 24] wrds of
        Left (MkSomeMnemonicError e) -> die' e
        Right mw -> pure mw
    acctWord <- parseHardenedIndex' accountIndex
    addrWord <- parseSoftIndex' addressIndex
    let Just acctIx = indexFromWord32 (fromIntegral acctWord)
        Just addrIx = indexFromWord32 (fromIntegral addrWord)
        rootK = Icarus.genMasterKeyFromMnemonic someMnemonic mempty
        icarusRole = if roleIndex == 0 then Icarus.UTxOExternal else Icarus.UTxOInternal
        acctK = Icarus.deriveAccountPrivateKey rootK acctIx
        addrK = Icarus.deriveAddressPrivateKey acctK icarusRole addrIx
        addrXPub = toXPub <$> addrK
        networkDisc = icarusNetworkDiscriminant protocolMagic
        addr = Icarus.paymentAddress networkDisc addrXPub
    outputBase58Address addr

bootstrapByronFromMnemonic :: Int -> T.Text -> Int -> Int -> IO ()
bootstrapByronFromMnemonic protocolMagic mnemonicText accountIndex addressIndex = do
    let wrds = T.words mnemonicText
    someMnemonic <- case mkSomeMnemonic @'[9, 12, 15, 18, 21, 24] wrds of
        Left (MkSomeMnemonicError e) -> die' e
        Right mw -> pure mw
    acctWord <- parseHardenedIndex' accountIndex
    addrWord <- parseSoftIndex' addressIndex
    let rootK = Byron.genMasterKeyFromMnemonic someMnemonic
        acctIx = wholeDomainIndex (fromIntegral acctWord)
        addrIx = wholeDomainIndex (fromIntegral addrWord)
        acctK = Byron.deriveAccountPrivateKey rootK acctIx
        addrK = Byron.deriveAddressPrivateKey acctK addrIx
        addrXPub = toXPub <$> addrK
        networkDisc = byronNetworkDiscriminant protocolMagic
        addr = Byron.paymentAddress networkDisc addrXPub
    outputBase58Address addr

bootstrapIcarusFromXPub :: Int -> T.Text -> IO ()
bootstrapIcarusFromXPub protocolMagic xpubHex = do
    xpub <- parseXPub xpubHex
    let networkDisc = icarusNetworkDiscriminant protocolMagic
        addr = Icarus.paymentAddress networkDisc (Icarus.liftXPub xpub)
    outputBase58Address addr

bootstrapByronFromXPub :: Int -> T.Text -> T.Text -> T.Text -> IO ()
bootstrapByronFromXPub protocolMagic xpubHex rootXPubHex derivationPath = do
    addrXPub <- parseXPub xpubHex
    rootXPub <- parseXPub rootXPubHex
    let segments = T.splitOn "/" derivationPath
    case segments of
        [acctT, addrT] -> do
            acctN <- parseDerivationSegment acctT
            addrN <- parseDerivationSegment addrT
            validateHardenedIndex "account" acctN
            validateSoftIndex "address index" addrN
            let acctIx = wholeDomainIndex (fromIntegral acctN)
                addrIx = wholeDomainIndex (fromIntegral addrN)
                byronKey = Byron.liftXPub rootXPub (acctIx, addrIx) addrXPub
                networkDisc = byronNetworkDiscriminant protocolMagic
                addr = Byron.paymentAddress networkDisc byronKey
            outputBase58Address addr
        _ -> die' ("Byron derivation path must have 2 segments: " <> T.unpack derivationPath)

outputBase58Address :: Address -> IO ()
outputBase58Address addr = BL8.putStrLn . Json.encodePretty . Json.Object $
    KM.fromList
        [ ("address_base58", Json.String (base58 addr))
        ]

icarusNetworkDiscriminant :: Int -> CA.NetworkDiscriminant Icarus.Icarus
icarusNetworkDiscriminant pm = case pm of
    764824073 -> Icarus.icarusMainnet
    633343913 -> Icarus.icarusStaging
    1097911063 -> Icarus.icarusTestnet
    2 -> Icarus.icarusPreview
    1 -> Icarus.icarusPreprod
    magic -> (CA.RequiresNetworkTag, CA.NetworkTag (fromIntegral magic))

byronNetworkDiscriminant :: Int -> CA.NetworkDiscriminant Icarus.Icarus
byronNetworkDiscriminant pm = case pm of
    764824073 -> Byron.byronMainnet
    633343913 -> Byron.byronStaging
    1097911063 -> Byron.byronTestnet
    2 -> Byron.byronPreview
    1 -> Byron.byronPreprod
    magic -> (CA.RequiresNetworkTag, CA.NetworkTag (fromIntegral magic))

validateProtocolMagic :: Int -> IO ()
validateProtocolMagic pm =
    unless (pm >= 0 && toInteger pm <= 0xffffffff) $
        die' "protocol_magic must be an unsigned 32-bit integer."

parseHardenedIndex' :: Int -> IO Integer
parseHardenedIndex' n
    | n < 0 || n > 0x7fffffff = die' ("Index out of range: " <> show n)
    | otherwise = pure (0x80000000 + toInteger n)

parseSoftIndex' :: Int -> IO Integer
parseSoftIndex' n
    | n < 0 || toInteger n > 0xffffffff = die' ("Index out of range: " <> show n)
    | otherwise = pure (toInteger n)

------------------------------------------------------------------------
-- helpers
------------------------------------------------------------------------

decodeHex :: T.Text -> BS.ByteString
decodeHex = decodeHexStr . T.unpack . T.strip

decodeHexStr :: String -> BS.ByteString
decodeHexStr str = BS.pack (go str)
  where
    go [] = []
    go [_] = error ("Odd-length hex: " <> str)
    go (a:b:rest) = fromIntegral (digitToInt a * 16 + digitToInt b) : go rest

digitToInt :: Char -> Int
digitToInt c
    | isDigit c = fromEnum c - fromEnum '0'
    | c >= 'a' && c <= 'f' = fromEnum c - fromEnum 'a' + 10
    | c >= 'A' && c <= 'F' = fromEnum c - fromEnum 'A' + 10
    | otherwise = error ("Invalid hex character: " <> [c])

toHex :: BS.ByteString -> T.Text
toHex = T.pack . concatMap (\w -> [hexDigit (w `div` 16), hexDigit (w `mod` 16)]) . BS.unpack
  where
    hexDigit n
        | n < 10 = toEnum (fromEnum '0' + fromIntegral n)
        | otherwise = toEnum (fromEnum 'a' + fromIntegral n - 10)

outputKeys :: [(T.Text, BS.ByteString)] -> IO ()
outputKeys pairs = BL8.putStrLn . Json.encodePretty . Json.Object $
    KM.fromList
        [ (Key.fromText k, Json.String (toHex v))
        | (k, v) <- pairs
        ]

parseRole :: Integer -> IO Role
parseRole = \case
    0 -> pure UTxOExternal
    1 -> pure UTxOInternal
    2 -> pure Stake
    other -> die' ("Unknown role: " <> show other)

requireText :: T.Text -> Json.Object -> IO T.Text
requireText key obj = case KM.lookup (Key.fromText key) obj of
    Just (Json.String v) -> pure v
    _ -> die' ("Missing required field: " <> T.unpack key)

lookupText :: T.Text -> Json.Object -> Maybe T.Text
lookupText key obj = case KM.lookup (Key.fromText key) obj of
    Just (Json.String v) -> Just v
    _ -> Nothing

requireInt :: T.Text -> Json.Object -> IO Int
requireInt key obj = case KM.lookup (Key.fromText key) obj of
    Just value@(Json.Number _) -> case Json.fromJSON value of
        Json.Success v -> pure v
        Json.Error e ->
            die' ("Invalid integer field " <> T.unpack key <> ": " <> e)
    _ -> die' ("Missing required integer field: " <> T.unpack key)

die' :: String -> IO a
die' msg = do
    B8.putStrLn $ "Error: " <> B8.pack msg
    exitFailure
