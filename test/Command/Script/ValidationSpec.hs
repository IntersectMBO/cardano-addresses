{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE QuasiQuotes #-}

module Command.Script.ValidationSpec
    ( spec
    ) where

import Prelude

import Cardano.Address.Script
    ( ErrRecommendedValidateScript (..)
    , ErrValidateScript (..)
    , ValidationLevel (..)
    , prettyErrValidateScript
    )
import Data.String.Interpolate
    ( iii )
import Test.Hspec
    ( Spec, SpecWith, it, shouldBe, shouldContain )
import Test.Utils
    ( cli, describeCmd )

spec :: Spec
spec = do
    describeCmd [ "script", "validate"] $ do
        specScriptValidated RequiredValidation
            [iii|#{verKeyH1}|]

        -- The script may also be supplied on stdin when the argument is omitted.
        specScriptValidatedFromStdin RequiredValidation
            [iii|at_least 2 [ #{verKeyH1}, #{verKeyH2}, #{verKeyH3} ]|]

        specScriptValidatedFromStdin RequiredValidation
            (verKeyH1 <> "\n")

        specScriptValidatedFromStdin RequiredValidation
            ("all [\n  " <> verKeyH1 <> ",\n  " <> verKeyH2 <> "\n]\n")

        -- Stdin is consumed in full: trailing lines or extra scripts must not
        -- be silently ignored after a valid first line.
        it "rejects stdin where a safe first line is followed by at_least 0 (required)" $ do
            (out, err) <- cli ["script", "validate", "--required"]
                ("all [" <> verKeyH1 <> "]\nat_least 0 [" <> verKeyH1 <> "]\n")
            out `shouldBe` ""
            err `shouldContain` prettyErrValidateScript Malformed

        it "rejects stdin where a safe first line is followed by at_least 0 (recommended)" $ do
            (out, err) <- cli ["script", "validate", "--recommended"]
                ("all [" <> verKeyH1 <> "]\nat_least 0 [" <> verKeyH1 <> "]\n")
            out `shouldBe` ""
            err `shouldContain` prettyErrValidateScript Malformed

        it "rejects stdin with trailing non-whitespace after a complete script" $ do
            (out, err) <- cli ["script", "validate"]
                (verKeyH1 <> "\nextra\n")
            out `shouldBe` ""
            err `shouldContain` prettyErrValidateScript Malformed

        specScriptValidated RequiredValidation
            [iii|at_least 2 [ #{verKeyH1}, #{verKeyH2}, #{verKeyH3} ]|]

        -- Thresholds that could be met solely by timelocks (without a
        -- signature) must be rejected, even when keys are also present.
        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|at_least 2 [ #{verKeyH1}, #{verKeyH2}, active_from 10, active_until 25]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|at_least 2 [ #{verKeyH1}, #{verKeyH2}, active_from 6, active_until 15]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|at_least 2 [ #{verKeyH1}, #{verKeyH2}, active_from 6, active_until 25]|]

        -- A higher threshold still requires every available key, so the
        -- timelocks cannot be used to bypass the signature requirement.
        specScriptValidated RequiredValidation
            [iii|at_least 3 [ #{verKeyH1}, #{verKeyH2}, active_from 10, active_until 25]|]

        -- The top-level empty 'all' is the long-standing RequiredValidation
        -- allowance; RecommendedValidation still rejects it.
        specScriptValidated RequiredValidation
            [iii|all []|]

        -- A nested empty 'all' is vacuously true on-ledger and is rejected when
        -- it can satisfy 'any' or weaken an 'at_least' threshold.
        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|any [all [], #{verKeyH1}]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|at_least 1 [all [], #{verKeyH1}, #{verKeyH2}]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|at_least 2 [ #{verKeyH1}, #{verKeyH2}, all []]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|any [all [all []], #{verKeyH1}]|]

        -- An empty 'all' under 'all' cannot weaken the signature requirement,
        -- so it remains accepted by required validation.
        specScriptValidated RequiredValidation
            [iii|all [all [], #{verKeyH1}]|]

        specScriptNotValidated Malformed RequiredValidation
            [iii|any [ #{verKeyH1}, #{verKeyH2}, active_from a]|]

        specScriptNotValidated (NotRecommended EmptyList) RecommendedValidation
            [iii|all []|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|all [active_from 100]|]

        specScriptNotValidated LedgerIncompatible RecommendedValidation
            [iii|all [active_from 100]|]

        -- Timelock-only thresholds are rejected: they impose no signature
        -- requirement and can be satisfied by choosing a validity interval.
        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|at_least 2 [ active_from 11, active_until 25]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|at_least 2 [ #{verKeyH1},  active_from 11, active_until 25]|]

        specScriptNotValidated LedgerIncompatible RecommendedValidation
            [iii|at_least 2 [ #{verKeyH1},  active_from 11, active_until 25]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|at_least 2 [ #{verKeyH1},  active_from 11, active_until 25, active_until 30]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|at_least 1 [ #{verKeyH1},  active_from 11, active_until 25, active_until 30]|]

        specScriptValidated RequiredValidation
            [iii|any [ #{verKeyH1}, #{verKeyH2}, #{verKeyH2}]|]

        specScriptNotValidated (NotRecommended DuplicateSignatures) RecommendedValidation
            [iii|any [ #{verKeyH1}, #{verKeyH2}, #{verKeyH2}]|]

        specScriptNotValidated (NotRecommended TimelockTrap) RecommendedValidation
            [iii|at_least 2 [all [#{verKeyH1}, active_from 100], all [#{verKeyH2}, active_until 50]]|]

        specScriptNotValidated (NotRecommended TimelockTrap) RecommendedValidation
            [iii|all [#{verKeyH1}, at_least 2 [all [#{verKeyH2}, active_from 100], all [#{verKeyH3}, active_until 50]]]|]

        specScriptNotValidated (NotRecommended DuplicateSignatures) RecommendedValidation
            [iii|at_least 2 [all [#{verKeyH1}], all [#{verKeyH1}]]|]

        specScriptNotValidated (NotRecommended DuplicateSignatures) RecommendedValidation
            [iii|at_least 2 [#{verKeyH1}, all [#{verKeyH1}]]|]

        specScriptNotValidated (NotRecommended DuplicateSignatures) RecommendedValidation
            [iii|at_least 2 [any [#{verKeyH1}, #{verKeyH2}], any [#{verKeyH1}, #{verKeyH2}]]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|at_least 0 [ #{verKeyH1}, #{verKeyH2} ]|]

        specScriptNotValidated LedgerIncompatible RecommendedValidation
            [iii|at_least 0 [ #{verKeyH1}, #{verKeyH2} ]|]

        -- RequireSomeOf 0 is ledger-incompatible even when nested under any or
        -- at_least; these shapes must not pass required validation.
        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|any [at_least 0 [ #{verKeyH1}, #{verKeyH2} ], #{verKeyH3}]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|at_least 1 [at_least 0 [ #{verKeyH1}, #{verKeyH2} ], #{verKeyH3}]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|at_least 2 [at_least 0 [ #{verKeyH1}, #{verKeyH2} ], #{verKeyH1}, #{verKeyH3}]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|all [any [at_least 0 [ #{verKeyH1}, #{verKeyH2} ], #{verKeyH3}], #{verKeyH1}]|]

        -- Any timelock can be ledger-satisfied without a signature by choosing
        -- an appropriate validity interval, so timelocks must not be usable to
        -- meet the threshold of an 'any' or 'at_least' without a signature.
        -- This covers both the original sentinel values and non-sentinel bypasses.
        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|any [active_from 0]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|any [active_from 0, #{verKeyH1}]|]

        specScriptNotValidated LedgerIncompatible RecommendedValidation
            [iii|any [active_from 0, #{verKeyH1}]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|at_least 1 [ #{verKeyH1}, active_from 0 ]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|all [any [active_from 0], #{verKeyH1}]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|any [active_until 18446744073709551615]|]

        -- Non-sentinel bypasses that previously slipped past the guard.
        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|any [active_from 1]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|any [active_until 18446744073709551614]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|any [active_until 1000000000000]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|at_least 1 [ #{verKeyH1}, active_from 1 ]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|at_least 1 [ #{verKeyH1}, active_until 1000000000000 ]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|all [any [active_from 1], #{verKeyH1}]|]

        -- Controls: timelocks are harmless inside 'all' or when the threshold
        -- genuinely requires more signatures than timelock-only branches.
        specScriptValidated RequiredValidation
            [iii|all [ #{verKeyH1}, active_from 0]|]

        specScriptValidated RequiredValidation
            [iii|at_least 2 [ #{verKeyH1}, #{verKeyH2}, active_from 0 ]|]

        specScriptValidated RequiredValidation
            [iii|at_least 2 [ #{verKeyH1}, #{verKeyH2}, active_from 1 ]|]

        -- at_least 256 must NOT be truncated to at_least 0; with only 2 keys
        -- it is correctly rejected as LedgerIncompatible.
        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|at_least 256 [ #{verKeyH1}, #{verKeyH2} ]|]

        specScriptNotValidated Malformed RequiredValidation
            [iii|at_least 18446744073709551618 [ #{verKeyH1}, #{verKeyH2} ]|]

        specScriptNotValidated NotUniformKeyType RequiredValidation
            [iii|any [ #{verKeyH1}, #{verKeyH4}]|]

        specScriptNotValidated NotUniformKeyType RecommendedValidation
            [iii|at_least 1 [ #{verKeyH1}, #{verKeyH4} ]|]

        specScriptValidated RequiredValidation
            [iii|all [ #{verKeyH5}, active_from 5001]|]

        specScriptValidated RequiredValidation
            [iii|all [ #{verKeyH6}, active_from 5001]|]

        specScriptValidated RequiredValidation
            [iii|all [ #{verKeyH7}, active_from 5001]|]

        -- The inner 'all' is satisfied solely by timelocks, so it must not be
        -- an alternative to the signature-bearing branch of the outer 'any'.
        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|any [ #{verKeyH5}, all [ active_from 5001, active_until 6001]]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|any [ #{verKeyH6}, all [ active_from 5001, active_until 6001]]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|any [ #{verKeyH7}, all [ active_from 5001, active_until 6001]]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|active_from 0|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|active_until 10|]

        specScriptNotValidated LedgerIncompatible RecommendedValidation
            [iii|active_from 0|]

        specScriptNotValidated LedgerIncompatible RecommendedValidation
            [iii|active_until 0|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|all [all []]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|all [all [all []]]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|all [active_from 0]|]

        specScriptNotValidated LedgerIncompatible RecommendedValidation
            [iii|all [active_from 0]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|all [all [active_from 0]]|]

        specScriptNotValidated LedgerIncompatible RequiredValidation
            [iii|all [active_until 0]|]

        specScriptNotValidated LedgerIncompatible RecommendedValidation
            [iii|all [active_until 0]|]

levelStr :: ValidationLevel -> String
levelStr = \case
    RequiredValidation -> "--required"
    RecommendedValidation -> "--recommended"

specScriptValidated :: ValidationLevel -> String -> SpecWith ()
specScriptValidated level script = it (script <> " => Validated.") $ do
    out <- cli (["script", "validate", levelStr level, script]) ""
    out `shouldBe` "Validated.\n"

-- | The script may also be supplied on stdin when the argument is omitted.
specScriptValidatedFromStdin :: ValidationLevel -> String -> SpecWith ()
specScriptValidatedFromStdin level script = it (script <> " (from stdin) => Validated.") $ do
    out <- cli (["script", "validate", levelStr level]) script
    out `shouldBe` "Validated.\n"

specScriptNotValidated :: ErrValidateScript -> ValidationLevel -> String -> SpecWith ()
specScriptNotValidated errMsg level script = it (script <> " => " <> show errMsg) $ do
    (out, err) <- cli (["script", "validate", levelStr level, script]) ""
    out `shouldBe` ("" :: String)
    err `shouldContain` prettyErrValidateScript errMsg

verKeyH1 :: String
verKeyH1 = "addr_shared_vkh1zxt0uvrza94h3hv4jpv0ttddgnwkvdgeyq8jf9w30mcs6y8w3nq"

verKeyH2 :: String
verKeyH2 = "addr_shared_vkh1y3zl4nqgm96ankt96dsdhc86vd5geny0wr7hu8cpzdfcqskq2cp"

verKeyH3 :: String
verKeyH3 = "addr_shared_vkh175wsm9ckhm3snwcsn72543yguxeuqm7v9r6kl6gx57h8gdydcd9"

verKeyH4 :: String
verKeyH4 = "stake_shared_vkh1nqc00hvlc6cq0sfhretk0rmzw8dywmusp8retuqnnxzajtzhjg5"

verKeyH5 :: String
verKeyH5 = "drep1y2qxs6anwflkqfvpxzg30k8pesr6gy8pgdmd8zppq8ffnksapjznm"

verKeyH6 :: String
verKeyH6 = "cc_cold1zfhc368fgydj0hx38qal2yeh8596q59vf4z2cpk4k6yp4hqy3mpsx"

verKeyH7 :: String
verKeyH7 = "cc_hot1qg6ck5scr3y0wjzf9jjxjl7wcslpy4yfzjesxyw5qg4knyg9ckh0d"
