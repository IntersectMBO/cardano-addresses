{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{-# OPTIONS_GHC -fno-warn-deprecations #-}

module Cardano.AddressSpec
    ( spec
    ) where

import Prelude

import Cardano.Address
    ( Address
    , HasNetworkDiscriminant (..)
    , PaymentAddress (..)
    , base58
    , bech32
    , bech32With
    , fromBase58
    , fromBech32
    , unAddress
    , unsafeMkAddress
    )
import Cardano.Address.Derivation
    ( Depth (..), XPub )
import Cardano.Address.Style.Byron
    ( Byron )
import Cardano.Address.Style.Icarus
    ( Icarus )
import Cardano.Codec.Bech32.Prefixes
    ( addr, addr_test, stake, stake_test )
import Codec.Binary.Bech32
    ( HumanReadablePart )
import Codec.Binary.Encoding
    ( AbstractEncoding (..), encode )
import Control.Monad
    ( forM_ )
import Data.Bits
    ( (.&.) )
import Data.Function
    ( (&) )
import Data.Text
    ( Text )
import Data.Text.Encoding
    ( decodeLatin1 )
import Data.Word
    ( Word8 )
import Test.Arbitrary
    ()
import Test.Hspec
    ( Spec, describe, it, shouldBe )
import Test.Hspec.QuickCheck
    ( prop )
import Test.QuickCheck
    ( Property, conjoin, counterexample, label, (===) )

import qualified Data.ByteString as BS
import qualified Data.Text as T

spec :: Spec
spec = describe "Text Encoding Roundtrips" $ do
    prop "base58 . fromBase58 - Byron" $
        prop_roundtripTextEncoding @Byron base58 fromBase58

    prop "base58 . fromBase58 - Icarus" $
        prop_roundtripTextEncoding @Icarus base58 fromBase58

    prop "bech32 . fromBech32 - Byron" $
        prop_roundtripTextEncoding @Byron bech32 fromBech32

    prop "bech32 . fromBech32 - Icarus" $
        prop_roundtripTextEncoding @Icarus bech32 fromBech32

    prop "fromBase58 rejects trailing bytes - Byron" $
        prop_rejectTrailingBytesFromBase58 @Byron

    prop "fromBase58 rejects trailing bytes - Icarus" $
        prop_rejectTrailingBytesFromBase58 @Icarus

    -- CVE-2025-XXXX regression controls:
    -- Valid legacy addresses must parse, but mutated variants with trailing
    -- bytes appended before Base58 re-encoding must be rejected.
    it "fromBase58 accepts valid Icarus control" $ do
        let Just addr = fromBase58 "Ae2tdPwUPEYz6ExfbWubiXPB6daUuhJxikMEb4eXRp5oKZBKZwrbJ2k7EZe"
        base58 addr `shouldBe` "Ae2tdPwUPEYz6ExfbWubiXPB6daUuhJxikMEb4eXRp5oKZBKZwrbJ2k7EZe"

    it "fromBase58 rejects mutated Icarus control" $ do
        fromBase58 "FHnt4NHDYS3mWHPRvgbJio3nHma3qW76bo7z9oYfDsie9GpqdUT5VFrQrVkhie5"
            `shouldBe` Nothing

    it "fromBase58 accepts valid Byron control" $ do
        let Just addr = fromBase58 "DdzFFzCqrht5csm2GKhnVrjzKpVHHQFNXUDhAFDyLWVY5w8ZsJRP2uhwZq2CEAVzDZXYXa4GvggqYEegQsdKAKikFfrrCoHheLH2Jskr"
        base58 addr `shouldBe` "DdzFFzCqrht5csm2GKhnVrjzKpVHHQFNXUDhAFDyLWVY5w8ZsJRP2uhwZq2CEAVzDZXYXa4GvggqYEegQsdKAKikFfrrCoHheLH2Jskr"

    it "fromBase58 rejects mutated Byron control" $ do
        fromBase58 "KjgoiXEdBrKbPJXtVLzpChsXvvj5FDS3jnjBLuPPRSQcTpbNEme4QBbvQCopCDNKVunvXRibDdSgk9pzKpX9Vz8QnyhCsoCBpDujrYqXaRpD"
            `shouldBe` Nothing

    -- The CBOR wrapper of a Byron/Icarus address must carry tag 24. Mutating
    -- the tag while keeping the payload and CRC valid must be rejected.
    prop "fromBase58 rejects Byron addresses whose CBOR tag is not 24" $
        prop_rejectNon24Tag @Byron

    prop "fromBase58 rejects Icarus addresses whose CBOR tag is not 24" $
        prop_rejectNon24Tag @Icarus

    describe "fromBech32 - HRP / address-type discrimination" $ do
        -- Regression for the bug where fromBech32 discarded the human-readable
        -- prefix and therefore accepted any bech32 string regardless of its
        -- prefix (e.g. a stake/drep string), and accepted an addr/addr_test
        -- prefix inconsistent with the payload's network tag.

        it "accepts a mainnet addr1 payload" $ do
            let Just addrM = fromBech32 mainnetAddr
            bech32 addrM `shouldBe` mainnetAddr

        it "accepts a testnet addr_test1 payload" $ do
            let Just addrT = fromBech32 testnetAddr
            bech32 addrT `shouldBe` testnetAddr

        it "rejects a testnet payload serialized with the mainnet addr prefix" $ do
            let Just addrT = fromBech32 testnetAddr
            fromBech32 (bech32With addr addrT) `shouldBe` Nothing

        it "rejects a mainnet payload serialized with the addr_test prefix" $ do
            let Just addrM = fromBech32 mainnetAddr
            fromBech32 (bech32With addr_test addrM) `shouldBe` Nothing

        it "accepts a mainnet stake1 reward payload" $ do
            let Just addrS = fromBech32 stakeAddr
            bech32 addrS `shouldBe` stakeAddr

        it "accepts a testnet stake_test1 reward payload" $ do
            let Just addrS = fromBech32 stakeTestAddr
            bech32 addrS `shouldBe` stakeTestAddr

        it "rejects a testnet reward payload serialized with the mainnet stake prefix" $ do
            let Just addrS = fromBech32 stakeTestAddr
            fromBech32 (bech32With stake addrS) `shouldBe` Nothing

        it "rejects a mainnet reward payload serialized with the stake_test prefix" $ do
            let Just addrS = fromBech32 stakeAddr
            fromBech32 (bech32With stake_test addrS) `shouldBe` Nothing

        it "rejects a payment payload serialized with the stake prefix" $ do
            let Just addrM = fromBech32 mainnetAddr
            fromBech32 (bech32With stake addrM) `shouldBe` Nothing

        it "rejects a drep1 payload (non-address HRP)" $
            fromBech32 drepAddr `shouldBe` Nothing

        it "rejects an invalid bech32 string" $
            fromBech32 "not a bech32 address" `shouldBe` Nothing

    describe "fromBech32 - payload structure validation" $ do
        forM_
            [ ("a reward payload with an addr prefix", rewardUnderAddr)
            , ("an empty payload with an addr_test prefix", emptyPayload)
            , ("a one-byte payload with an addr prefix", oneBytePayload)
            , ("an unknown address type 8 payload", unknownType8)
            ] $ \(name, txt) ->
            it ("rejects " <> name) $
                fromBech32 txt `shouldBe` Nothing

        it "accepts network tag 3 only under addr_test1 (not addr1)" $ do
            let bytes = BS.cons 0x63 credential
            fromBech32 enterpriseNet3 `shouldBe` Just (unsafeMkAddress bytes)
            bech32 (unsafeMkAddress bytes) `shouldBe` enterpriseNet3
            fromBech32 enterpriseNet3UnderAddr `shouldBe` Nothing

        it "accepts odd reserved reward network tags only under stake_test1" $ do
            let bytes = BS.cons 0xe3 credential
            fromBech32 rewardNet3 `shouldBe` Just (unsafeMkAddress bytes)
            bech32 (unsafeMkAddress bytes) `shouldBe` rewardNet3
            fromBech32 rewardNet3UnderStake `shouldBe` Nothing

        it "accepts the valid enterprise mainnet control" $ do
            let bytes = BS.cons 0x61 credential
            fromBech32 validEnterpriseCtrl `shouldBe` Just (unsafeMkAddress bytes)
            fromBech32 (encodedWith addr bytes) `shouldBe` Just (unsafeMkAddress bytes)

        forM_ [0x00, 0x10, 0x20, 0x30] $ \hdr -> do
            let bytes = BS.cons hdr (credential <> credential)
            it ("accepts base address type " <> show (hdr `div` 16)) $
                fromBech32 (encodedWith (expectedHrp hdr) bytes)
                    `shouldBe` Just (unsafeMkAddress bytes)
            it ("rejects truncated base address type " <> show (hdr `div` 16)) $
                fromBech32 (encodedWith (expectedHrp hdr) (BS.cons hdr credential))
                    `shouldBe` Nothing
            it ("rejects extended base address type " <> show (hdr `div` 16)) $
                fromBech32 (encodedWith (expectedHrp hdr)
                    (BS.cons hdr (credential <> credential <> BS.singleton 0)))
                    `shouldBe` Nothing

        forM_ [0x40, 0x50] $ \hdr -> do
            let validRest = credential <> "\x80\x02\x03\x04"
                bytes = BS.cons hdr validRest
            it ("accepts pointer address type " <> show (hdr `div` 16)) $
                fromBech32 (encodedWith (expectedHrp hdr) bytes)
                    `shouldBe` Just (unsafeMkAddress bytes)
            forM_
                [ ("missing pointer", credential)
                , ("truncated pointer varint", credential <> "\x80")
                , ("trailing byte after pointer", validRest <> "\x00")
                ] $ \(name, rest) ->
                it ("rejects " <> name <> " for pointer type " <> show (hdr `div` 16)) $
                    fromBech32 (encodedWith (expectedHrp hdr) (BS.cons hdr rest))
                        `shouldBe` Nothing

        forM_ [0x60, 0x70, 0xe0, 0xf0] $ \hdr -> do
            let bytes = BS.cons hdr credential
            it ("accepts single-credential address type " <> show (hdr `div` 16)) $
                fromBech32 (encodedWith (expectedHrp hdr) bytes)
                    `shouldBe` Just (unsafeMkAddress bytes)
            forM_
                [ ("empty", BS.empty)
                , ("short", BS.init credential)
                , ("trailing byte", credential <> BS.singleton 0)
                ] $ \(name, rest) ->
                it ("rejects " <> name <> " payload for type " <> show (hdr `div` 16)) $
                    fromBech32 (encodedWith (expectedHrp hdr) (BS.cons hdr rest))
                        `shouldBe` Nothing

        forM_ [0x80, 0x90, 0xa0, 0xb0, 0xc0, 0xd0] $ \hdr ->
            it ("rejects unknown address type " <> show (hdr `div` 16)) $
                fromBech32 (encodedWith (expectedHrp hdr) (BS.cons hdr (credential <> credential)))
                    `shouldBe` Nothing

        forM_ [0..15] $ \tag -> do
            let enterpriseHdr = 0x60 + tag
                rewardHdr = 0xe0 + tag
                enterprise = BS.cons enterpriseHdr credential
                reward = BS.cons rewardHdr credential
            it ("accepts enterprise address with network tag " <> show tag) $
                fromBech32 (encodedWith (expectedHrp enterpriseHdr) enterprise)
                    `shouldBe` Just (unsafeMkAddress enterprise)
            it ("rejects enterprise address with network tag " <> show tag <> " under other prefixes") $
                forM_ (filter (/= expectedHrp enterpriseHdr) [addr, addr_test, stake, stake_test]) $ \hrp ->
                    fromBech32 (encodedWith hrp enterprise) `shouldBe` Nothing
            it ("accepts reward address with network tag " <> show tag) $
                fromBech32 (encodedWith (expectedHrp rewardHdr) reward)
                    `shouldBe` Just (unsafeMkAddress reward)
            it ("rejects reward address with network tag " <> show tag <> " under payment prefixes") $
                forM_ [addr, addr_test] $ \hrp ->
                    fromBech32 (encodedWith hrp reward) `shouldBe` Nothing

  where
    -- CIP-5 example addresses (see Command/Address/*Spec.hs)
    mainnetAddr = "addr1v9u5vlrf4xkxv2qpwngf6cjhtw542ayty80v8dyr49rf5eg0kvk0f"
    rewardUnderAddr = "addr1uyqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqvlf58w"
    emptyPayload = "addr_test1yvklnf"
    oneBytePayload = "addr1qyzgwurf"
    enterpriseNet3 = "addr_test1vvqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqd6jj5z"
    enterpriseNet3UnderAddr = "addr1vvqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqkqklmq"
    rewardNet3 = "stake_test1uvqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqdjv2rg"
    rewardNet3UnderStake = "stake1uvqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqq22ke8j"
    unknownType8 = "addr1syqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqnxn5ww"
    validEnterpriseCtrl = "addr1vyqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqkdl5mw"

    credential :: BS.ByteString
    credential = BS.replicate 28 0

    encodedWith :: HumanReadablePart -> BS.ByteString -> Text
    encodedWith hrp = decodeLatin1 . encode (EBech32 hrp)

    expectedHrp :: Word8 -> HumanReadablePart
    expectedHrp w8
        | isReward && (w8 .&. 0x0f) == 1 = stake
        | isReward = stake_test
        | (w8 .&. 0x0f) == 1 = addr
        | otherwise = addr_test
      where
        isReward = (w8 .&. 0xf0) `elem` [0xe0, 0xf0]
    testnetAddr = "addr_test1vpu5vlrf4xkxv2qpwngf6cjhtw542ayty80v8dyr49rf5eg57c2qv"
    stakeAddr = "stake1u8a3dk68y6echdmfmnvm8mej8u5truwv8ufmv830w5a45tchraf0h"
    stakeTestAddr = "stake_test1uta3dk68y6echdmfmnvm8mej8u5truwv8ufmv830w5a45tcsy7qty"
    drepAddr = "drep1y2jmg4g450lced7q9n34rq6d5vjwkm0ugx6h0894u6ur92s9txn3a"

-- Ensure that any address public key can be encoded to an address and that the
-- address can be encoded and decoded without issues.
prop_roundtripTextEncoding
    :: forall k. (PaymentAddress k)
    => (Address -> Text)
        -- ^ encode to 'Text'
    -> (Text -> Maybe Address)
        -- ^ decode from 'Text'
    -> k 'PaymentK XPub
        -- ^ An arbitrary public key
    -> NetworkDiscriminant k
        -- ^ An arbitrary network discriminant
    -> Property
prop_roundtripTextEncoding encode decode addXPub discrimination =
    (result == pure address)
        & counterexample (unlines
            [ "Address " <> T.unpack (encode address)
            , "↳       " <> maybe "ø" (T.unpack . encode) result
            ])
        & label (show $ addressDiscrimination @k discrimination)
  where
    address = paymentAddress discrimination addXPub
    result  = decode (encode address)

-- | Appending trailing bytes to a valid address and re-encoding in base58
-- should be rejected by 'fromBase58'.
prop_rejectTrailingBytesFromBase58
    :: forall k. (PaymentAddress k)
    => k 'PaymentK XPub
    -> NetworkDiscriminant k
    -> Property
prop_rejectTrailingBytesFromBase58 addXPub discrimination =
    fromBase58 malformedText === Nothing
  where
    address = paymentAddress discrimination addXPub
    malformedBytes = unAddress address <> BS.singleton 0
    malformedText = decodeLatin1 $ encode EBase58 malformedBytes

-- | Replacing the wrapper CBOR tag 24 (@d818@) with tag 25 (@d819@) in a
-- Byron/Icarus address, while keeping the payload and CRC intact, must be
-- rejected by 'fromBase58'.
prop_rejectNon24Tag
    :: forall k. (PaymentAddress k)
    => k 'PaymentK XPub
    -> NetworkDiscriminant k
    -> Property
prop_rejectNon24Tag addXPub discrimination =
    conjoin
        [ BS.take 3 validBytes === "\x82\xd8\x18"
        , fromBase58 malformedText === Nothing
        ]
  where
    address = paymentAddress discrimination addXPub
    validBytes = unAddress address
    malformedBytes = BS.take 1 validBytes <> "\xd8\x19" <> BS.drop 3 validBytes
    malformedText = decodeLatin1 $ encode EBase58 malformedBytes
