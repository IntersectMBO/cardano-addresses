{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Vendored from @cardano-crypto@ (Apache-2.0).
module Cardano.Address.Crypto.Wallet.Encrypted
    ( EncryptedKey
    , encryptedKey
    , unEncryptedKey
    , Signature(..)
    -- * Methods
    , encryptedCreate
    , encryptedCreateDirectWithTweak
    , encryptedChangePass
    , encryptedSign
    , encryptedPublic
    , encryptedChainCode
    , encryptedDerivePrivate
    , encryptedDerivePublic
    , encryptedDerivePublicMaybe
    ) where

import Control.DeepSeq
import Data.Maybe
    ( fromMaybe )
import Data.Word
import Foreign.C.Types
import Foreign.Ptr
import Prelude

import Crypto.Error
import Data.ByteArray
    ( ByteArrayAccess, withByteArray )
import qualified Data.ByteArray as BA
import Data.ByteString
    ( ByteString )
import qualified Data.ByteString as BS
import System.IO.Unsafe

import Cardano.Address.Crypto.Wallet.Types
    ( DerivationIndex, DerivationScheme (..) )

totalKeySize :: Int
totalKeySize = encryptedKeySize + publicKeySize + ccSize

--totalPublicKeySize :: Int
--totalPublicKeySize = publicKeySize + ccSize

secretSeedSize :: Int
secretSeedSize = 32

encryptedKeySize :: Int
encryptedKeySize = 64

publicKeySize :: Int
publicKeySize = 32

ccSize :: Int
ccSize = 32

masterKeyGenerationSize :: Int
masterKeyGenerationSize = encryptedKeySize + ccSize

signatureSize :: Int
signatureSize = 64

publicKeyOffset :: Int
publicKeyOffset = encryptedKeySize

ccOffset :: Int
ccOffset = publicKeyOffset + publicKeySize

newtype Signature = Signature ByteString
    deriving (NFData)

newtype EncryptedKey = EncryptedKey ByteString
    deriving (NFData, ByteArrayAccess)

type PublicKey = ByteString
type ChainCode = ByteString

data PassPhrase

-- | Create an encryped key from binary representation.
--
-- If the binary is not of the right size, Nothing is returned
encryptedKey :: ByteString -> Maybe EncryptedKey
encryptedKey ba
    | BA.length ba == totalKeySize = Just $ EncryptedKey ba
    | otherwise                   = Nothing

unEncryptedKey :: EncryptedKey -> ByteString
unEncryptedKey (EncryptedKey e) = e

-- | Create a new encrypted key from the secret, encrypting the secret in memory
-- using the passphrase. Both the secret and the chain code must be 32 bytes.
encryptedCreate :: (ByteArrayAccess passphrase, ByteArrayAccess secret, ByteArrayAccess cc)
                => secret
                -> passphrase
                -> cc
                -> CryptoFailable EncryptedKey
encryptedCreate sec pass cc
    | BA.length sec /= secretSeedSize = CryptoFailed CryptoError_SecretKeySizeInvalid
    | BA.length cc /= ccSize          = CryptoFailed CryptoError_SecretKeySizeInvalid
    | otherwise                       = unsafePerformIO $ do
        (r, k) <- BA.allocRet totalKeySize $ \ekey ->
            withByteArray sec  $ \psec  ->
            withByteArray pass $ \ppass ->
            withByteArray cc   $ \pcc   ->
                wallet_encrypted_from_secret ppass (fromIntegral $ BA.length pass) psec pcc ekey
        if r == 0
            then return $ CryptoPassed $ EncryptedKey k
            else return $ CryptoFailed CryptoError_SecretKeyStructureInvalid

-- | Create a new encrypted key using the output of the masterKeyGeneration directly (96 bytes)
-- using the encryption passphrase. Fails with an error if the secret is not 96 bytes.
encryptedCreateDirectWithTweak :: (ByteArrayAccess passphrase, ByteArrayAccess secret)
                               => secret
                               -> passphrase
                               -> EncryptedKey
encryptedCreateDirectWithTweak sec pass
    | BA.length sec /= masterKeyGenerationSize =
        error ("encryptedCreateDirectWithTweak: secret needs to be "
            ++ show masterKeyGenerationSize ++ " bytes, got : "
            ++ show (BA.length sec))
    | otherwise =
        EncryptedKey $ BA.allocAndFreeze totalKeySize $ \ekey ->
            withByteArray sec  $ \psec  ->
            withByteArray pass $ \ppass -> do
                _ <- wallet_encrypted_new_from_mkg ppass (fromIntegral $ BA.length pass) psec ekey
                return ()

-- | Create a new encrypted key that uses a different passphrase
encryptedChangePass :: (ByteArrayAccess oldPassPhrase, ByteArrayAccess newPassPhrase)
                    => oldPassPhrase -- ^ passphrase to decrypt the current encrypted key
                    -> newPassPhrase -- ^ new passphrase to use for the new encrypted key
                    -> EncryptedKey  -- ^ Key using the old pass phrase
                    -> EncryptedKey  -- ^ Key using the new pass phrase
encryptedChangePass oldPass newPass (EncryptedKey okey) =
    EncryptedKey $ BA.allocAndFreeze totalKeySize $ \ekey ->
        withByteArray oldPass $ \opass  ->
        withByteArray newPass $ \npass  ->
        withByteArray okey    $ \oldkey ->
            wallet_encrypted_change_pass oldkey
                         opass (fromIntegral $ BA.length oldPass)
                         npass (fromIntegral $ BA.length newPass)
                         ekey

-- | Sign using the encrypted keys and temporarly decrypt the secret in memory
-- with a minimal memory footprint.
encryptedSign :: (ByteArrayAccess passphrase, ByteArrayAccess msg)
              => EncryptedKey
              -> passphrase
              -> msg
              -> Signature
encryptedSign (EncryptedKey ekey) pass msg =
    Signature $ BA.allocAndFreeze signatureSize $ \sig ->
        withByteArray ekey $ \k ->
        withByteArray pass $ \p ->
        withByteArray msg  $ \m ->
            wallet_encrypted_sign k p (fromIntegral $ BA.length pass) m (fromIntegral $ BA.length msg) sig

encryptedDerivePrivate :: (ByteArrayAccess passphrase)
                       => DerivationScheme
                       -> EncryptedKey
                       -> passphrase
                       -> DerivationIndex
                       -> EncryptedKey
encryptedDerivePrivate dscheme (EncryptedKey parent) pass childIndex =
    let kbs :: ByteString
        kbs = BA.allocAndFreeze totalKeySize $ \ekey ->
            withByteArray pass   $ \ppass   ->
            withByteArray parent $ \pparent ->
                wallet_encrypted_derive_private pparent ppass (fromIntegral $ BA.length pass) childIndex ekey (dschemeToC dscheme)
    -- C layer zeroes the whole 128-byte key on invalid V2 derivation
    -- (unclamped scalar or scalar addition carry). Reject it explicitly so
    -- callers never treat a sentinel zero key as valid key material.
     in if dscheme == DerivationScheme2 && kbs == BS.replicate totalKeySize 0
            then error "encryptedDerivePrivate: invalid DerivationScheme2 parent extended private key"
            else EncryptedKey kbs

encryptedDerivePublic :: DerivationScheme
                      -> (PublicKey, ChainCode)
                      -> DerivationIndex
                      -> (PublicKey, ChainCode)
encryptedDerivePublic dscheme key childIndex =
    fromMaybe (error "encrypted derive public: invalid public key or index")
        $ encryptedDerivePublicMaybe dscheme key childIndex

encryptedDerivePublicMaybe :: DerivationScheme
                           -> (PublicKey, ChainCode)
                           -> DerivationIndex
                           -> Maybe (PublicKey, ChainCode)
encryptedDerivePublicMaybe dscheme (pub, cc) childIndex
    | childIndex >= 0x80000000 = Nothing
    | BA.length pub /= publicKeySize = Nothing
    | BA.length cc /= ccSize = Nothing
    | otherwise                = unsafePerformIO $ do
        ((r, newCC), newPub) <-
                BA.allocRet publicKeySize $ \outPub ->
                BA.allocRet ccSize        $ \outCc  ->
                withByteArray pub         $ \ppub   ->
                withByteArray cc          $ \pcc    ->
                    wallet_encrypted_derive_public ppub pcc childIndex outPub outCc (dschemeToC dscheme)
        return $ if r == 0 then Just (newPub, newCC) else Nothing

-- | Get the public part of an encrypted key
encryptedPublic :: EncryptedKey -> ByteString
encryptedPublic (EncryptedKey ekey) = sub publicKeyOffset publicKeySize ekey

-- | Get the chain code part of an encrypted key
encryptedChainCode :: EncryptedKey -> ByteString
encryptedChainCode (EncryptedKey ekey) = sub ccOffset ccSize ekey

sub :: BA.ByteArray c => Int -> Int -> c -> c
sub ofs sz = BA.take sz . BA.drop ofs

-- map to the C enum : derivation_scheme_mode
type CDerivationScheme = CInt

dschemeToC :: DerivationScheme -> CDerivationScheme
dschemeToC DerivationScheme1 = 1
dschemeToC DerivationScheme2 = 2

-- return 0 if success, otherwise 1 if structure of seed not proper
foreign import ccall "wallet_encrypted_from_secret"
    wallet_encrypted_from_secret :: Ptr PassPhrase -> Word32
                                 -> Ptr Word8 -- 32 bytes "seed secret key" (non extended)
                                 -> Ptr Word8 -- 32 bytes ChainCode
                                 -> Ptr EncryptedKey
                                 -> IO CInt

foreign import ccall "wallet_encrypted_new_from_mkg"
    wallet_encrypted_new_from_mkg :: Ptr PassPhrase -> Word32
                                  -> Ptr Word8 -- 96 bytes master key generation
                                  -> Ptr EncryptedKey
                                  -> IO CInt

foreign import ccall "wallet_encrypted_sign"
    wallet_encrypted_sign :: Ptr EncryptedKey
                          -> Ptr PassPhrase -> Word32
                          -> Ptr Word8 -> Word32
                          -> Ptr Signature
                          -> IO ()

foreign import ccall "wallet_encrypted_derive_private"
    wallet_encrypted_derive_private :: Ptr EncryptedKey
                                    -> Ptr PassPhrase -> Word32
                                    -> DerivationIndex -- index
                                    -> Ptr EncryptedKey
                                    -> CDerivationScheme
                                    -> IO ()

foreign import ccall "wallet_encrypted_derive_public"
    wallet_encrypted_derive_public :: Ptr PublicKey
                                   -> Ptr ChainCode
                                   -> DerivationIndex
                                   -> Ptr PublicKey
                                   -> Ptr ChainCode
                                   -> CDerivationScheme
                                   -> IO CInt

foreign import ccall "wallet_encrypted_change_pass"
    wallet_encrypted_change_pass :: Ptr EncryptedKey
                                 -> Ptr PassPhrase -> Word32
                                 -> Ptr PassPhrase -> Word32
                                 -> Ptr EncryptedKey
                                 -> IO ()
