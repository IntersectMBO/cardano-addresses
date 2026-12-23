{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{-# OPTIONS_GHC -fno-warn-orphans #-}

module Cardano.Address.DerivationSpec
    ( spec
    ) where

import Prelude

import Cardano.Address.Crypto
    ( ChainCode (..), DerivationScheme (..), XPub (..) )
import Cardano.Address.Derivation
    ( Depth (..)
    , DerivationType (..)
    , Index (..)
    , XPrv
    , deriveXPub
    , indexFromWord32
    , nextIndex
    , sign
    , toXPub
    , verify
    , wholeDomainIndex
    , xprvChainCode
    , xprvFromBytes
    , xprvToBytes
    , xpubChainCode
    , xpubFromBytes
    , xpubToBytes
    )
import Control.Monad
    ( foldM )
import Data.ByteArray
    ( ScrubbedBytes )
import Data.ByteString
    ( ByteString )
import Data.String
    ( IsString (..) )
import Test.Hspec
    ( Spec, describe, it, shouldBe )
import Test.Hspec.QuickCheck
    ( prop )
import Test.QuickCheck
    ( Arbitrary (..), Property, counterexample, property, (===) )

import qualified Data.ByteString as BS

import Test.Arbitrary
    ()

spec :: Spec
spec = describe "Checking auxiliary address derivations types" $ do
    describe "Bounded / Indexed relationship" $ do
        it "nextIndex maxBound for Hardened indices should result in failure" $
            nextIndex (maxBound @(Index 'Hardened _)) `shouldBe` Nothing
        it "nextIndex maxBound for Soft indices should result in failure" $
            nextIndex (maxBound @(Index 'Soft _)) `shouldBe` Nothing
        it "nextIndex maxBound for WholeDomain indices should result in failure" $
            nextIndex (maxBound @(Index 'WholeDomain _)) `shouldBe` Nothing

    describe "nextIndex behaviour" $ do
        it "Index @'Hardened _" (property $ prop_nextIndex @'Hardened @_)
        it "Index @'Soft _" (property $ prop_nextIndex @'Soft @_)
        it "Index @'WholeDomain _" (property $ prop_nextIndex @'WholeDomain @_)

    describe "Indexed Roundtrip" $ do
        it "Index @'WholeDomain _" (property prop_roundtripIndexedWholeDomain)
        it "Index @'Soft _" (property prop_roundtripIndexedSoft)

    describe "XPub / XPrv properties" $ do
        prop "roundtripping: xpubToBytes . xpubFromBytes" $
            prop_roundtripBytes xpubToBytes xpubFromBytes
        prop "roundtripping: xprvToBytes . xprvFromBytes" $
            prop_roundtripBytes xprvToBytes xprvFromBytes
        prop "forall xprv. xprvChainCode xprv == xpubChainCode (toXPub xprv)"
            prop_chainCodeInvariance
        prop "forall xprv msg. 'verify' ('toXPub' xprv) msg ('sign' xprv msg) == 'True'"
            prop_publicKeySignature

    describe "deriveXPub - invalid public keys" $ do
        it "returns Nothing for a non-curve public key" $ do
            let bad = XPub (BS.cons 0x02 $ BS.replicate 31 0)
                    (ChainCode $ BS.replicate 32 0)
                ix = wholeDomainIndex 0
            deriveXPub DerivationScheme1 bad ix `shouldBe` Nothing
            deriveXPub DerivationScheme2 bad ix `shouldBe` Nothing

        it "stops a derivation chain on a non-curve public key" $ do
            let bad = XPub (BS.cons 0x02 $ BS.replicate 31 0)
                    (ChainCode $ BS.replicate 32 0)
                ixs = map wholeDomainIndex [0, 1, 2]
            foldM (deriveXPub DerivationScheme2) bad ixs `shouldBe` Nothing

        it "returns Nothing when public key or chain code size is invalid" $ do
            let cc = ChainCode $ BS.replicate 32 0
                badPub = XPub (BS.replicate 31 0) cc
                badCC = XPub (BS.replicate 32 0) (ChainCode $ BS.replicate 31 0)
                ix = wholeDomainIndex 0
            deriveXPub DerivationScheme2 badPub ix `shouldBe` Nothing
            deriveXPub DerivationScheme2 badCC ix `shouldBe` Nothing

{-------------------------------------------------------------------------------
                               Properties
-------------------------------------------------------------------------------}

prop_publicKeySignature
    :: XPrv
    -> ScrubbedBytes
    -> Property
prop_publicKeySignature xprv msg =
    verify (toXPub xprv) msg (sign xprv msg) === True

prop_chainCodeInvariance
    :: XPrv
    -> Property
prop_chainCodeInvariance xprv =
    xprvChainCode xprv === xpubChainCode (toXPub xprv)

prop_roundtripBytes
    :: (Eq a, Show a)
    => (a -> ByteString)
    -> (ByteString -> Maybe a)
    -> a
    -> Property
prop_roundtripBytes encode decode a =
    decode (encode a) === pure a

prop_nextIndex
    :: forall derivationType depth.
       Bounded (Index derivationType depth)
    => Index derivationType depth
    -> Property
prop_nextIndex ix =
    case nextIndex ix of
        Nothing ->
            ix === maxBound
        Just ix' ->
            counterexample ("ix' = " ++ show ix') $
                indexToWord32 ix' === indexToWord32 ix + 1

prop_roundtripIndexedWholeDomain :: Index 'WholeDomain 'AccountK -> Property
prop_roundtripIndexedWholeDomain ix = (indexFromWord32 . indexToWord32) ix === Just ix

prop_roundtripIndexedSoft :: Index 'Soft 'PaymentK -> Property
prop_roundtripIndexedSoft ix = (indexFromWord32 . indexToWord32) ix === Just ix

{-------------------------------------------------------------------------------
                             Arbitrary Instances
-------------------------------------------------------------------------------}

instance Arbitrary ScrubbedBytes where
    arbitrary = fromString <$> arbitrary
