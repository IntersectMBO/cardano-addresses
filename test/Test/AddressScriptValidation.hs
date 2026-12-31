{-# LANGUAGE FlexibleContexts #-}

module Test.AddressScriptValidation
    ( specAddressScriptValidation
    , paymentKeyHash1
    , paymentKeyHash2
    , stakeKeyHash1
    , stakeKeyHash2
    ) where

import Prelude

import Cardano.Address.Script
    ( ErrRecommendedValidateScript (..)
    , ErrValidateScript (..)
    , prettyErrValidateScript
    )
import System.Exit
    ( ExitCode (..) )
import Test.Hspec
    ( Expectation, SpecWith, it, shouldBe, shouldContain )
import Test.Utils
    ( cli )

import qualified Data.Text as T

paymentKeyHash1 :: String
paymentKeyHash1 =
    "addr_shared_vkh1zxt0uvrza94h3hv4jpv0ttddgnwkvdgeyq8jf9w30mcs6y8w3nq"

paymentKeyHash2 :: String
paymentKeyHash2 =
    "addr_shared_vkh1y3zl4nqgm96ankt96dsdhc86vd5geny0wr7hu8cpzdfcqskq2cp"

stakeKeyHash1 :: String
stakeKeyHash1 =
    "stake_shared_vkh1nqc00hvlc6cq0sfhretk0rmzw8dywmusp8retuqnnxzajtzhjg5"

stakeKeyHash2 :: String
stakeKeyHash2 =
    "stake_shared_vkh1s83wxcrxgvgeladux5hdcrmgca6tvunmywaudpuz8tqd75suu9j"

-- | Regression tests for the validation level applied when deriving a
-- fund-bearing address from a native script.
specAddressScriptValidation
    :: [String]
    -> String
    -> (String -> IO String)
    -> String
    -> String
    -> SpecWith ()
specAddressScriptValidation cmd stdin expectedFromHash key1 key2 = do
    it "rejects a timelock trap with equal boundaries" $
        expectRejected cmd stdin
            ("all [" <> key1 <> ", active_from 100, active_until 100]")
            (NotRecommended TimelockTrap)

    it "rejects a timelock trap with reversed boundaries" $
        expectRejected cmd stdin
            ("all [" <> key1 <> ", active_from 150, active_until 100]")
            (NotRecommended TimelockTrap)

    it "rejects a timelock trap in a nested all" $
        expectRejected cmd stdin
            ("all [all [" <> key1 <> ", active_from 150], active_until 100]")
            (NotRecommended TimelockTrap)

    it "rejects a vacuous active_until 0 timelock" $
        expectRejected cmd stdin
            ("all [" <> key1 <> ", active_until 0]")
            (NotRecommended TimelockTrap)

    it "rejects a timelock trap across mandatory at_least branches" $
        expectRejected cmd stdin
            ( "at_least 2 [all [" <> key1 <> ", active_from 100, active_until 100]"
            <> ", all [" <> key2 <> ", active_from 100, active_until 100]]"
            )
            (NotRecommended TimelockTrap)

    it "rejects duplicate signers in at_least" $
        expectRejected cmd stdin
            ("at_least 2 [" <> key1 <> ", " <> key1 <> "]")
            (NotRecommended DuplicateSignatures)

    it "rejects duplicate signers wrapped in all inside at_least" $
        expectRejected cmd stdin
            ("at_least 2 [all [" <> key1 <> "], all [" <> key1 <> "]]")
            (NotRecommended DuplicateSignatures)

    it "rejects overlapping any branches inside at_least" $
        expectRejected cmd stdin
            ( "at_least 2 [any [" <> key1 <> ", " <> key2 <> "]"
            <> ", any [" <> key1 <> ", " <> key2 <> "]]"
            )
            (NotRecommended DuplicateSignatures)

    it "rejects duplicate signers in all" $
        expectRejected cmd stdin
            ("all [" <> key1 <> ", " <> key1 <> "]")
            (NotRecommended DuplicateSignatures)

    it "rejects a threshold that distinct signers cannot meet" $
        expectRejected cmd stdin
            ("at_least 3 [" <> key1 <> ", " <> key2 <> ", active_from 100]")
            (NotRecommended ListTooSmall)

    it "rejects a signature-free empty all" $
        expectRejected cmd stdin "all []" (NotRecommended EmptyList)

    it "rejects a signature-free timelock script (required validation)" $
        expectRejected cmd stdin "all [active_from 100]" LedgerIncompatible

    it "accepts a valid timelock interval" $
        expectAccepted cmd stdin expectedFromHash
            ("all [" <> key1 <> ", active_from 100, active_until 200]")

    it "accepts a valid timelock interval with distinct signers" $
        expectAccepted cmd stdin expectedFromHash
            ("all [" <> key1 <> ", " <> key2 <> ", active_from 100, active_until 200]")

    it "accepts an honest at_least threshold" $
        expectAccepted cmd stdin expectedFromHash
            ("at_least 2 [" <> key1 <> ", " <> key2 <> "]")

expectRejected :: [String] -> String -> String -> ErrValidateScript -> Expectation
expectRejected cmd stdin script err = do
    (exit, out, errOut) <- cli (cmd <> [script]) stdin
    exit `shouldBe` ExitFailure 1
    out `shouldBe` ""
    errOut `shouldContain` prettyErrValidateScript err

expectAccepted
    :: [String]
    -> String
    -> (String -> IO String)
    -> String
    -> Expectation
expectAccepted cmd stdin expectedFromHash script = do
    hash <- cli [ "script", "hash", script ] ""
    want <- expectedFromHash (T.unpack (T.strip (T.pack hash)))
    (exit, out, errOut) <- cli (cmd <> [script]) stdin
    exit `shouldBe` ExitSuccess
    errOut `shouldBe` ""
    T.strip (T.pack out) `shouldBe` T.strip (T.pack want)
