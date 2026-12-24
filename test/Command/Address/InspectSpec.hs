{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Command.Address.InspectSpec
    ( spec
    ) where

import Prelude

import Cardano.Address.Crypto
    ( crc32 )
import Cardano.Codec.Cbor
    ( encodeBytes, toStrictByteString )
import Codec.Binary.Encoding
    ( AbstractEncoding (..), encode )
import Control.Monad
    ( forM_ )
import Data.ByteString
    ( ByteString )
import Data.Text.Encoding
    ( decodeLatin1 )
import Data.Word
    ( Word8 )
import Test.Arbitrary
    ( unsafeFromHex )
import Test.Hspec
    ( Spec
    , SpecWith
    , expectationFailure
    , it
    , shouldBe
    , shouldContain
    , shouldNotContain
    )
import Test.Utils
    ( SchemaRef, cli, describeCmd, validateJSON )

import qualified Codec.CBOR.Encoding as CBOR
import qualified Data.Aeson as Json
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy.Char8 as BL8
import qualified Data.Text as T

spec :: Spec
spec = describeCmd [ "address", "inspect" ] $ do
    specInspectAddress ["Byron", "none", "\"address_type\": 8", "\"address_type_name\": \"byron\"", "\"byron_address_type\": 0"] []
        "37btjrVyb4KEgoGCHJ7XFaJRLBRiVuvcrQWPpp4HeaxdTxhKwQjXHNKL4\
        \3NhXaQNa862BmxSFXZFKqPqbxRc3kCUeTRMwjJevFeCKokBG7A7num5Wh"

    specInspectAddress ["Byron", "address_index", "account_index", "\"address_type\": 8", "\"byron_address_type\": 0"]
        [ "--root"
        , "root_xvk18amv7cs8kj0mxpk0l3vk2w6g22vyf7y5texr9huevqg9kd3dav\
          \gv5j52xrfcf90kxx2zdrrl826pzc2kptgwegzzzpfgddwqkrk2gpclvvx76"
        ]
        "DdzFFzCqrht5csm2GKhnVrjzKpVHHQFNXUDhAFDyLWVY5w8ZsJRP2uhwZ\
        \q2CEAVzDZXYXa4GvggqYEegQsdKAKikFfrrCoHheLH2Jskr"

    specInspectAddress ["Icarus", "none", "\"address_type\": 8", "\"address_type_name\": \"icarus\"", "\"network_name\": null", "\"byron_address_type\": 0"] []
        "Ae2tdPwUPEYz6ExfbWubiXPB6daUuhJxikMEb4eXRp5oKZBKZwrbJ2k7EZe"

    specInspectAddress ["Shelley", "none", "\"address_type\": 6", "\"address_type_name\": \"enterprise\""] []
        "addr_test1vpu5vlrf4xkxv2qpwngf6cjhtw542ayty80v8dyr49rf5eg57c2qv"

    specInspectAddress ["Shelley", "by value", "\"address_type\": 0", "\"address_type_name\": \"base\""] []
        "addr_test1qdu5vlrf4xkxv2qpwngf6cjhtw542ayty80v8dyr49rf5ew\
        \vxwdrt70qlcpeeagscasafhffqsxy36t90ldv06wqrk2qxgu0tq"

    specInspectAddress ["Shelley", "by pointer", "\"address_type\": 4", "\"address_type_name\": \"pointer\""] []
        "addr_test1gw2fxv2umyhttkxyxp8x0dlpdt3k6cwng5pxj3jhsydzer5ph3wczvf2djvepr"

    -- reward account: keyhash28
    specInspectAddress ["Shelley", "by value", "stake_key_hash", "\"address_type_name\": \"reward\""] []
        "stake_test1upshvetj09hxjcm9v9jxgunjv4ehxmr0d3hkcmmvdakx7mql2k54z"
    specInspectAddress ["Shelley", "by value", "stake_key_hash_bech32"] []
        "stake_test1upshvetj09hxjcm9v9jxgunjv4ehxmr0d3hkcmmvdakx7mql2k54z"
    specInspectAddress ["\"address_type\": 14"] []
        "stake_test1upshvetj09hxjcm9v9jxgunjv4ehxmr0d3hkcmmvdakx7mql2k54z"

    -- reward account: scripthash28
    -- Regression test for using the wrong CIP5 bech32 prefix for script
    -- hashes (stake_vkh instead of script). The buggy output would allow
    -- re-feeding the hash to `address stake` and creating an unspendable
    -- key-hash reward address.
    specInspectAddress
        [ "Shelley", "by value"
        , "stake_script_hash"
        , "\"stake_script_hash_bech32\": \"script1v9mx2unede5kxetpv3j8yun9wdekcmmvdakx7mr0d3hkcsq9sd9\""
        , "\"address_type_name\": \"reward\""
        ]
        []
        "stake_test17pshvetj09hxjcm9v9jxgunjv4ehxmr0d3hkcmmvdakx7mqkz25zz"
    specInspectAddressNotContain
        [ "stake_vkh1v9mx2unede5kxetpv3j8yun9wdekcmmvdakx7mr0d3hkcjpqtv8"
        , "stake_shared_hash"
        ]
        "stake_test17pshvetj09hxjcm9v9jxgunjv4ehxmr0d3hkcmmvdakx7mqkz25zz"
    specInspectAddress ["\"address_type\": 15"] []
        "stake_test17pshvetj09hxjcm9v9jxgunjv4ehxmr0d3hkcmmvdakx7mqkz25zz"

    -- cardano-cli generated --testnet-magic 42 addresses
    specInspectAddress ["Shelley", "by value", "stake_key_hash", "spending_key_hash", "\"network_name\": \"testnet\""] []
        "addr_test1qpwr8l57ceql23ylyprl6qgct239lxph8clwxy5w8r4qdz8ct9uut5a\
        \hmxqkgwy9ecn5carsv39frsgsq09u70wmqwhqjqcjqs"
    specInspectAddress ["\"address_type\": 0"] []
        "addr_test1qpwr8l57ceql23ylyprl6qgct239lxph8clwxy5w8r4qdz8ct9uut5a\
        \hmxqkgwy9ecn5carsv39frsgsq09u70wmqwhqjqcjqs"
    specInspectAddress ["Shelley", "by value", "stake_key_hash"] []
        "stake_test1uru9j7w96wmanqty8zzuuf6vw3cxgj53cygq8j708hds8tsntl0j7"
    specInspectAddress ["Shelley", "by value", "stake_key_hash_bech32"] []
        "stake_test1uru9j7w96wmanqty8zzuuf6vw3cxgj53cygq8j708hds8tsntl0j7"
    specInspectAddress ["\"address_type\": 14"] []
        "stake_test1uru9j7w96wmanqty8zzuuf6vw3cxgj53cygq8j708hds8tsntl0j7"

    -- cardano-cli generated --mainnet addresses
    specInspectAddress ["Shelley", "by value", "stake_key_hash", "spending_key_hash", "\"network_name\": \"mainnet\""] []
        "addr1q9777p2w2hqa3cl0ah97pdwyavjnpf0ex3muvqgttavjxhku2rp98h9drzkdf\
        \va8ea775jszmd799k59aknpvqyn6wwqwll7uw"
    specInspectAddress ["\"address_type\": 0"] []
        "addr1q9777p2w2hqa3cl0ah97pdwyavjnpf0ex3muvqgttavjxhku2rp98h9drzkdf\
        \va8ea775jszmd799k59aknpvqyn6wwqwll7uw"
    specInspectAddress ["Shelley", "by value", "stake_key_hash"] []
        "stake1u8w9psjnmjk33tx5kwnu7l02fgpdklzjm2z7mfskqzfa88qsjpk8l"
    specInspectAddress ["Shelley", "by value", "stake_key_hash_bech32"] []
        "stake1u8w9psjnmjk33tx5kwnu7l02fgpdklzjm2z7mfskqzfa88qsjpk8l"
    specInspectAddress ["\"address_type\": 14"] []
        "stake1u8w9psjnmjk33tx5kwnu7l02fgpdklzjm2z7mfskqzfa88qsjpk8l"

    -- Payment address from script hash
    -- $ cardano-address recovery-phrase generate --size 15 > phrase.prv
    -- $ cardano-address key from-recovery-phrase Shared < phrase.prv > root_shared.xsk
    -- $ cardano-address key child 1854H/1815H/0H/0/0 < root_shared.xsk | cardano-address key public --without-chain-code > addr_shared.vk
    -- $ cardano-address key child 1854H/1815H/0H/2/0 < root_shared.xsk | cardano-address key public --without-chain-code > stake_shared.vk
    -- $ cardano-address script hash "all [$(cat addr_shared.vk), $(cat stake_shared.vk)]" > script.hash
    -- $ cardano-address address payment --network-tag testnet < script.hash
    specInspectAddress
        [ "Shelley", "none"
        , "\"address_type\": 7"
        , "spending_script_hash"
        , "\"spending_script_hash_bech32\": \"script1vm623wxs8da7wg0lvxudtfqx53klnzmc2cpk2uff8exxgyw60f0\""
        ]
        []
        "addr_test1wpn0f29c6qahheeplasm34dyq6jxm7vt0ptqxet39ylyceqjwaqmt"
    specInspectAddressNotContain
        [ "addr_shared_vkh"
        , "spending_shared_hash"
        ]
        "addr_test1wpn0f29c6qahheeplasm34dyq6jxm7vt0ptqxet39ylyceqjwaqmt"

    -- Base address with both payment and stake credentials coming from a
    -- script hash (address type 3). Both script hashes must use the CIP5
    -- 'script' prefix, not any verification-key-hash prefix.
    specInspectAddress
        [ "Shelley", "by value"
        , "\"address_type\": 3"
        , "spending_script_hash"
        , "stake_script_hash"
        , "\"spending_script_hash_bech32\": \"script1vm623wxs8da7wg0lvxudtfqx53klnzmc2cpk2uff8exxgyw60f0\""
        , "\"stake_script_hash_bech32\": \"script1vm623wxs8da7wg0lvxudtfqx53klnzmc2cpk2uff8exxgyw60f0\""
        ]
        []
        "addr_test1xpn0f29c6qahheeplasm34dyq6jxm7vt0ptqxet39ylycerx7j5t35pm00njrlmphr26gp4ydhuck7zkqdjhz2f7f3jqjapjfr"
    specInspectAddressNotContain
        [ "addr_shared_vkh"
        , "stake_shared_vkh"
        , "spending_shared_hash"
        , "stake_shared_hash"
        ]
        "addr_test1xpn0f29c6qahheeplasm34dyq6jxm7vt0ptqxet39ylycerx7j5t35pm00njrlmphr26gp4ydhuck7zkqdjhz2f7f3jqjapjfr"

    specInspectMalformed
        "💩"

    specInspectInvalid "Invalid human-readable prefix." []
        "addr1upshvetj09hxjcm9v9jxgunjv4ehxmr0d3hkcmmvdakx7mq726p32"

    specInspectInvalid "Wrong input size of 28" []
        "79467c69a9ac66280174d09d62575ba955748b21dec3b483a9469a65"

    -- 33-byte long reward payload (invalid for a stake credential hash)
    specInspectInvalid "Invalid human-readable prefix." []
        "stake_test17pshvetj09hxjcm9v9jxgunjv4ehxmr0d3hkcmmvdakx7mrgdp5xsxstuzl"

    -- Provided key is not the root key.
    specInspectInvalid "Failed to decrypt derivation path"
        [ "--root"
        , "root_xvk1kvz64d7yggggk5uc8kf8t8jjmh3djlx7ksr2xu25na5ypjzjs5\
          \9j8ym5gqga8un7yg8e6et6sex8kx0cejwjtz8gh8pj0zg7kc53nuqd92dr7"
        ]
        "DdzFFzCqrht5csm2GKhnVrjzKpVHHQFNXUDhAFDyLWVY5w8ZsJRP2uhwZ\
        \q2CEAVzDZXYXa4GvggqYEegQsdKAKikFfrrCoHheLH2Jskr"

    -- Invalid CRC (negative control)
    specInspectInvalid "non-matching crc32" []
        "Ae2tdPwUPEZ5QJkfzoJgarugsX3rUVbTjg8nqTYmuy2c2msy5augpnm91ZR"

    -- CVE-2025-XXXX regression controls:
    -- Valid legacy addresses must inspect successfully.
    specInspectAddress ["Icarus", "none", "\"address_type\": 8", "\"byron_address_type\": 0"] []
        "Ae2tdPwUPEYz6ExfbWubiXPB6daUuhJxikMEb4eXRp5oKZBKZwrbJ2k7EZe"

    specInspectAddress ["Byron", "none", "\"address_type\": 8", "\"byron_address_type\": 0"] []
        "DdzFFzCqrht5csm2GKhnVrjzKpVHHQFNXUDhAFDyLWVY5w8ZsJRP2uhwZq2CEAVzDZXYXa4GvggqYEegQsdKAKikFfrrCoHheLH2Jskr"

    -- A redeem address (payload type 2) is a valid Icarus-style address and
    -- must surface the payload type without changing the legacy address_type.
    specInspectAddress
        [ "Icarus", "none"
        , "\"address_type\": 8"
        , "\"address_type_name\": \"icarus\""
        , "\"byron_address_type\": 2"
        ]
        []
        (craftedByronAddress (BS.replicate 28 0xab) 2)

    -- The legacy script type and unknown payload types are rejected, matching
    -- the ledger's AddrSpendingData decoding.
    specInspectInvalid "unsupported Byron address type: 1" []
        (craftedByronAddress (BS.replicate 28 0xab) 1)
    specInspectInvalid "unsupported Byron address type: 3" []
        (craftedByronAddress (BS.replicate 28 0xab) 3)

    -- The address root must be a 28-byte digest.
    specInspectInvalid "invalid Byron address root length: expected 28 bytes, got 27" []
        (craftedByronAddress (BS.replicate 27 0xab) 0)

    -- Mutated addresses with trailing bytes must be rejected.
    specInspectInvalid "Leftovers when decoding CBOR" []
        "FHnt4NHDYS3mWHPRvgbJio3nHma3qW76bo7z9oYfDsie9GpqdUT5VFrQrVkhie5"

    specInspectInvalid "Leftovers when decoding CBOR" []
        "KjgoiXEdBrKbPJXtVLzpChsXvvj5FDS3jnjBLuPPRSQcTpbNEme4QBbvQCopCDNKVunvXRibDdSgk9pzKpX9Vz8QnyhCsoCBpDujrYqXaRpD"

    -- Byron address whose wrapper carries the required CBOR tag 24: must
    -- inspect successfully.
    specInspectAddress ["Byron", "none", "\"address_type\": 8", "\"byron_address_type\": 0"] []
        (byronAddrWithWrapperTag "\xd8\x18")

    -- Keeping the payload and CRC valid but using tag 25 instead of tag 24
    -- must be rejected, matching the Cardano ledger's decoding.
    specInspectInvalid "unexpected CBOR tag" []
        (byronAddrWithWrapperTag "\xd8\x19")

    -- Same check with a tag encoded on a single byte (tag 23, @d7@).
    specInspectInvalid "unexpected CBOR tag" []
        (byronAddrWithWrapperTag "\xd7")

-- | Build a Byron-style address from an arbitrary payload root and payload
-- address type, with an empty attributes map.
craftedByronAddress :: ByteString -> Word8 -> String
craftedByronAddress root addrType = T.unpack $ decodeLatin1 $ encode EBase58 $
    toStrictByteString $ mconcat
        [ CBOR.encodeListLen 2
        , CBOR.encodeTag 24
        , encodeBytes payload
        , CBOR.encodeWord32 (crc32 payload)
        ]
  where
    payload = toStrictByteString $ mconcat
        [ CBOR.encodeListLen 3
        , encodeBytes root
        , CBOR.encodeMapLen 0
        , CBOR.encodeWord8 addrType
        ]

specInspectAddress :: [String] -> [String] -> String -> SpecWith ()
specInspectAddress mustHave args addr = it addr $ do
    (out, err) <- cli ([ "address", "inspect" ] <> args) addr
    err `shouldBe` ("" :: String)
    case Json.eitherDecode (BL8.pack out) of
        Left e -> expectationFailure $ "malformed JSON: " <> show e
        Right json -> validateJSON schema json >>= \case
            [] -> forM_ mustHave (shouldContain out)
            es -> expectationFailure $ "invalid JSON: " <> unlines es
  where
    schema :: SchemaRef
    schema = "./schemas/address-inspect.json"

-- | Verify that 'address inspect' succeeds and that its output does NOT
-- contain any of the given substrings.
specInspectAddressNotContain :: [String] -> String -> SpecWith ()
specInspectAddressNotContain mustNotHave addr = it (addr <> " (negative checks)") $ do
    (out, err) <- cli [ "address", "inspect" ] addr
    err `shouldBe` ("" :: String)
    case Json.eitherDecode (BL8.pack out) of
        Left e -> expectationFailure $ "malformed JSON: " <> show e
        Right json -> validateJSON schema json >>= \case
            [] -> forM_ mustNotHave (shouldNotContain out)
            es -> expectationFailure $ "invalid JSON: " <> unlines es
  where
    schema :: SchemaRef
    schema = "./schemas/address-inspect.json"

specInspectMalformed :: String -> SpecWith ()
specInspectMalformed str = it ("malformed: " <> str) $ do
    (out, err) <- cli [ "address", "inspect" ] str
    out `shouldBe` ("" :: String)
    err `shouldContain` "Couldn't detect input encoding?"

specInspectInvalid :: String -> [String] -> String -> SpecWith ()
specInspectInvalid errstr args str = it ("invalid: " <> str) $ do
    (out, err) <- cli ([ "address", "inspect" ] <> args) str
    out `shouldBe` ("" :: String)
    err `shouldContain` errstr

-- | Re-encode a fixture Byron address (a valid mainnet address whose CBOR
-- wrapper is @[24, payload, crc32]@) after replacing the wrapper tag bytes.
-- The payload and CRC stay untouched, so the only difference is the tag.
byronAddrWithWrapperTag :: ByteString -> String
byronAddrWithWrapperTag wrapperTag = T.unpack $ decodeLatin1 $ encode EBase58 $
    BS.take 1 fixture <> wrapperTag <> BS.drop 3 fixture
  where
    fixture = unsafeFromHex
        "82d818584283581ca08bcb9e5e8cd30d5aea6d434c46abd8604fe4907d\
        \56b9730ca28ce5a101581e581c22e25f2464ec7295b556d86d0ec33bc1\
        \a681e7656da92dbc0582f5e4001a3abe2aa5"
