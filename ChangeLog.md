## [4.4.0]


## [4.3.0]

### Fixed

- `key from-recovery-phrase` now rejects `--from-file`, `--sensitive`, and `--silent` without `--passphrase` (and warns on an empty encoded passphrase), preventing silent second-factor omission.
- `key from-recovery-phrase byron` now rejects `--passphrase` instead of silently discarding it.
- `address inspect` now validates the Byron/Icarus payload address type, rejecting the legacy script type (`1`) and unknown types like the ledger does, and checks that the address root is 28 bytes. Byron and Icarus output also includes the payload type as `byron_address_type` (`0` for verification keys, `2` for redeem keys), while the existing `address_type`/`address_type_name` output is unchanged.
- Serialize script lists with definite-length CBOR at every length, matching cardano-api and the ledger; previously lists of 24 or more elements used indefinite-length arrays, producing different bytes and script hashes.
- Reject empty `RequireAllOf` subterms (`all []`) that are nested under `any` or `at_least` as `LedgerIncompatible` during required validation, preventing signature-free spending and threshold weakening. The long-standing top-level `all []` allowance at required validation is preserved; recommended validation still rejects it.
- Browser WASM `derive` now enforces strict CIP-1852 derivation-path parsing/validation (optional `m/`, hardened markers, purpose `1852H`/coin `1815H`, index ranges) and no longer accepts arbitrary/malformed segments.
- Browser WASM numeric fields (`protocol_magic` and bootstrap indexes) are now validated as exact integers in range instead of being rounded/wrapped.

### Security

- `address payment`/`address stake`/`address delegation` now apply recommended script validation and reject scripts with contradictory timelocks, duplicate signers that weaken thresholds, or other unsafe patterns instead of emitting a fundable address.
- `encryptedCreateDirectWithTweak` now rejects inputs other than 96 bytes before calling the C implementation, preventing an out-of-bounds read on undersized master key generation output.
- `encryptedCreate` now rejects chain codes other than 32 bytes before calling the C implementation, preventing an out-of-bounds read of adjacent memory into the returned key's chain code.
- `address payment`/`address stake`/`address delegation` now reject scripts that fail required validation (e.g. ledger-incompatible scripts satisfiable without a signature) instead of emitting a fundable address.
- `script validate` now reads and consumes all of stdin (rather than only the first line) when validating a script from stdin, so trailing lines or extra scripts are not silently ignored.
- `script hash` and `script preimage` now read and consume all of stdin (rather than only the first line) when the script argument is omitted, so trailing lines or extra scripts are not silently ignored.
- Required script validation now rejects scripts that can be satisfied without any signature, including timelock-only scripts and nested empty `all` subterms.
- Recommended script validation now detects conflicting timelocks spread across mandatory `at_least` branches and duplicate signers hidden in nested `all`/`any` wrappers. It also rejects `at_least m` scripts where a single signer can satisfy `m` branches through nested `all`/`any` wrappers (e.g. `at_least 2 [A, any [A, B]]`) and `all` scripts satisfiable by a single signer despite having multiple non-timelock branches (e.g. `all [any [A, B], A]`, including timelock-wrapped branches and script templates).
- JSON parsing of scripts and cosigner templates now rejects objects carrying more than one constructor key (e.g. both `all` and `any`, or `all` and `active_from`) instead of silently keeping only one branch.
- `address inspect`/`address delegation`/`address pointer` (CLI and WASM inspect path) now reject bech32 addresses whose human-readable prefix does not match the payload type and network tag.
- `Cardano.Address.fromBech32` now validates the address type nibble and payload length/pointer encoding (including reward-payload HRP confusion, empty payloads, and truncated or malformed credential/pointer payloads) instead of relying only on the HRP's network bit.
- Public extended-key derivation now zero-initializes output buffers and propagates Ed25519 point-addition failures, returning `Nothing` for non-curve public keys instead of exposing uninitialized memory.
- `DerivationScheme2` private derivation now checks BIP32-Ed25519 scalar clamping and detects the final carry in `scalar_add_no_overflow`, zeroing the output instead of truncating the 256-bit sum; this prevents a public/private derivation mismatch for unclamped extended private keys while preserving compatibility with Byron (`DerivationScheme1`) keys. Invalid `DerivationScheme2` derivations now fail instead of silently returning an all-zero key.
- Shelley bech32 address HRPs now follow CIP-19 strictly: only network tag `1` is mainnet (`addr`/`stake`), while tags `0` and reserved `2..15` use `addr_test`/`stake_test` in `addressHrp`, `fromBech32`, and `address payment`/`address stake` generation. Previously only bit 0 was checked, so odd reserved tags could be presented as mainnet addresses.
- `--network-tag` now rejects values outside `Word32` range instead of wrapping silently.
- Shelley bech32 address HRPs now follow CIP-19 strictly: only network tag `1` is mainnet (`addr`/`stake`), while tags `0` and reserved `2..15` use `addr_test`/`stake_test` in `addressHrp`, `fromBech32`, and `address payment`/`address stake` generation. Previously only bit 0 was checked, so odd reserved tags could be presented as mainnet addresses.
- `--network-tag` now rejects values outside `Word32` range instead of wrapping silently.

### Security

- Override the docs toolchain's transitive `websocket-driver` to `0.8.3` (with `websocket-extensions` `0.3.0`) to remediate its resource-exhaustion and uncaught-exception advisories; the current Docusaurus release still pulls the vulnerable version via `sockjs`/`faye-websocket`.
- Override the docs toolchain's transitive `serialize-javascript` to `7.1.3`, `css-what` to `8.1.0`, `minimatch` to `11.0.25`, `postcss-selector-parser` to `7.1.8`, `parse5` to `8.1.1`, and `domutils` to `4.1.0` to remediate their published advisories; the current Docusaurus release still pulls the vulnerable versions. Patch `domutils` to keep the deprecated `domhandler` type-predicate re-exports required by Docusaurus's CJS `css-select`/`cheerio` transitive dependencies.
- Replace the docs toolchain's unpatched `html-minifier-terser` (affected by template-delimiter injection, quadratic-time ReDoS, and custom-fragment XSS advisories through `8.0.0`) with the patched `html-minifier` `5.6.4` via an npm override alias, adding CJS `require` compatibility for Docusaurus's SSG minifier, disabling synchronous minification of the dev EJS template in `html-webpack-plugin`, and dropping deprecated minifier options.

## [4.2.0]  - 2026-11-27

### Added

- New `Cardano.Address.Discovery` module providing pure, chain-free discovery of Shelley payment addresses (external and internal chains) and governance credentials from an account public key. See `discover`, `discoverFrom`, `prettyErrDiscovery`, `DiscoveryResult`, `DiscoveryAddressType`, `DiscoveredAddress`, `DiscoveredCredential`, and `ErrDiscovery`. `DiscoveryResult`, `DiscoveredAddress` and `DiscoveredCredential` have `ToJSON` instances, and `DiscoveryResult` is a `Semigroup` so partial ranges can be coalesced.
- New `address discover` command that derives base or enterprise payment addresses on the external and internal chains, plus stake, DRep and committee credentials, from an `acct_xvk`, `acct_xsk` or `root_xsk` key. It supports `--gap`, `--from`, `--type`, `--network-tag` and TSV or `--json` output, with a published JSON schema.
- `key walletid` now accepts `root_shared_xsk` keys.

### Fixed

- Reject nested `RequireSomeOf 0` scripts (i.e. `at_least 0`) as `LedgerIncompatible` regardless of context; previously the fund-loss guard only fired at the top level and under `all`, so an always-satisfied `at_least 0` branch could be hidden under `any` or a sibling `at_least`.
- Fixed `address inspect` (and `Shelley.inspectAddress` / `Shelley.eitherInspectAddress`) encoding script hashes with verification-key Bech32 prefixes instead of the CIP-5 `script` prefix. Previously `stake_script_hash_bech32` was emitted as `stake_vkh1…`, and spending/stake script hashes were also exposed as `spending_shared_hash_bech32` / `stake_shared_hash_bech32` using `addr_shared_vkh1…` / `stake_shared_vkh1…`. These values could be fed back into `address stake` and silently rebuild an unspendable key-hash reward address from a script reward account. Script hashes are now correctly encoded with the `script1…` prefix, and the misleading `*_shared_hash` fields have been removed.
- Fixed `Codec.Binary.Encoding.detectEncoding` so that Base58 strings without a Bech32 separator (`1`) are no longer misclassified as Bech32, uppercase Bech32 strings are recognised correctly, and the separator is always taken to be the last `1` in the string (BIP-0173). This affects `address inspect`, `key inspect`, `script inspect` and the browser WASM entry points that rely on encoding detection.
- `--passphrase from-octets` now reports a clean error on malformed input instead of crashing with `Prelude.read: no parse`. Values outside the byte range (e.g. `[256]` or `[-1]`) are also rejected instead of being silently wrapped to a different passphrase.
- Required script validation now rejects `any` and `at_least` branches whose threshold can be satisfied solely by timelock conditions without a signature; timelocks remain allowed where a signature is still required, such as inside `all` or under higher thresholds.
- Script JSON parsing now rejects `at_least` values outside `0..maxBound @Int` instead of wrapping them; `RequireSomeOf` thresholds are serialized as unsigned CBOR and rejected during required validation when they exceed `maxBound @Int`.
- `Cardano.Address.Derivation.nextIndex` now returns `Nothing` at `maxBound` for `Index 'WholeDomain` instead of wrapping to index 0.
- `Shelley.mkNetworkDiscriminant` now rejects negative network tags instead of wrapping them to valid `Word32` tags; browser/WASM network parsing reports `Invalid network` for non-numeric or negative input instead of throwing a partial `read` exception.
- `key walletid` now fails on invalid 96-byte extended private keys instead of hashing the internal error string and emitting a deterministic bogus wallet ID.

### Changed

- The `address inspect` JSON schema now matches emitted output by declaring `address_type`, using `spending_script_hash` / `stake_script_hash` property names, and disallowing undeclared properties.
- CI now runs Windows Haskell jobs with Git Bash and without MSYS2/base-action system installs, and selects Command Line Tools on macOS to avoid the SDK/Xcode linker mismatch; matrix and artifact naming was simplified.
- Numerous JS and GitHub Actions dependency bumps.

## [4.1.0] - 2026-10-14

### Fixed

- Reject Byron addresses whose CBOR wrapper uses a tag other than the required tag 24, making decoding consistent with the Cardano ledger
- `Cardano.Address.fromBech32` now validates the human-readable prefix against the payload, rejecting non-address prefixes (e.g. `stake`, `drep`) and an `addr`/`addr_test` prefix inconsistent with the payload's network tag
- Reject `RequireSomeOf 0` scripts (i.e. `at_least 0`) as `LedgerIncompatible`, as such a script is trivially satisfiable (fund-loss guard)
- Reject script and `cosigner#` numbers outside the `Int` range instead of silently truncating them, e.g. `at_least 256` is no longer wrapped to `0`
- `key hash` and `script validate` now exit with a non-zero status when the input cannot be processed: `script hash` reports a `NotUniformKeyType` error on stderr instead of exiting 0, and `script validate` does the same for `Not validated: ...` failures

### Added

- `key inspect` accepts raw base16 and base58 input as well as non-extended keys, and now inspects key hashes and governance credentials
- New `script inspect` command that inspects script hashes and governance script credentials; it accepts bech32, base16 and base58 input
- `address inspect` now reports human-readable address and network names
- `key hash`, `address payment`, `address stake` and `address bootstrap` accept raw base16 and base58 input in addition to bech32; a raw 28-byte value is rejected as ambiguous because it may be a key hash or a script hash
- `script hash`, `script preimage` and `script validate` read the script from stdin when the script argument is omitted
- Errors on unparsable stdin are now unambiguous: they clearly state the accepted encodings (bech32, base16 and base58), and `key inspect` / `script inspect` surface the underlying `Bech32 error` instead of a generic message
- Enriched command-line help: standardized group help text and leaf commands documented with usage details and examples, backed by help-content tests. The documentation front page now highlights the exposed features.

### Security

- Remediated advisories in the documentation toolchain:
  - `braces` stack-exhaustion DoS in the recursive AST walkers (GHSA-vfj7-8cjw-p6xm / CVE-2026-93687) — no upstream fix exists, so a `patch-package` patch bounds the AST nesting depth
  - `serialize-javascript` code-injection/DoS/XSS (CVE-2026-34043, CVE-2026-97711) — override to 7.1.2
  - `minimatch` nested-extglob ReDoS (GHSA-23c5-xmqv-rm74 / CVE-2026-27904) — override to 10.2.6 with a `serve-handler` patch
  - `uuid` out-of-bounds buffer write in v3/v5/v6 (GHSA-w5hq-g745-h8pq / CVE-2026-41907) — override to 11.1.1
  - `tinypool` prototype-pollution RCE (GHSA-5gmw-xhrv-c9v3 / CVE-2026-104848) — override to 2.2.0
  - `http-cache-semantics` cross-user cache disclosure (GHSA-ch52-4w7c-c8xp / CVE-2026-93748) — override to 4.3.0
  - `postcss-selector-parser` quadratic-time flat-selector parsing DoS (GHSA-rj75-hqrm-r3gf) — override to 7.1.6

### Changed

- CI hardening: pinned third-party actions and remote scripts, disabled persisted checkout credentials and prevented artifact poisoning; added grouped Dependabot configuration
- Numerous JS dependency bumps

## [4.0.8] - 2026-08-14

### Fixed

- Reject script templates whose cosigners object contains two entries resolving to the same cosigner index
- Numerous JS dependency bumps

### Added

- Adding experimental ZKP powered key ownership proving instructions

## [4.0.7] - 2026-07-07

### Fixed

- Make cbor reading of byron and icarus stricter - no trailing bytes accepted
- Do not allow indices with negative values in derivation paths

### Added

- add CIP-1852 compliant key derivation in non-intrusive way to the current one

## [4.0.6] - 2026-06-22

### Fixed

- Handle timelock script boundaries in the secure way

## [4.0.5] - 2026-06-05

### Fixed

- Full Word domain is no longer allowed for RequireSomeOf coefficient and Cosigner number — the upper bound is now maxBound @Int everywhere

## [4.0.4] - 2026-05-28

### Added

- Relax N in RequiredSomeOf in Script to accommodate the possible number of participants above 255. Add data constructor `BigNInRequiredSomeOf` to `ErrRecommendedValidateScrip`
- Relax the number of `Cosigner` to accommodate the possible number of participants above 255. Add `BigCosignerNumber` constructor to `ErrValidateScriptTemplate`

## [4.0.3] - 2026-05-22

### Added

- Automated draft release preparation by creating fixed part and extracting the latest entries from `Changelog.md`
- Fix `spanish` last word in dictionary
- Fixed cross-compilation (from Linux to Windows) by replacing runtime `git` call in `System.Git.TH` with CPP macro (ie., `GITREV`) defaulting to "unknown" but allowing overriding via `-DGITREV`
- Fix `nix develop` to work smoothly, adding darwin to packages when `nix build`, adding `nix-build` for docker plus docs how to do everything
- Integrate `Docusaurus` with README
- Fixed Haddock and Tests Coverage deployment and presentation
- Many stylistic improvements to docs, badges, etc.
- Significant improvements to workflow pipelines, start basing on devX
- Fix CI caching
- Add WASM support, add CI checks and an [example app](https://intersectmbo.github.io/cardano-addresses/browser/)
- Add [web docs](https://intersectmbo.github.io/cardano-addresses/)

## [4.0.2] - 2025-12-30

### Added

- Fixed `keyHashFromText`

## [4.0.1] - 2025-10-30

### Added

- Support for other languages, i.e., `spanish`, `italian`, `french`, `korean` and `japanese` in mnemonic generation
- Extend upper bound `optparse-applicative` to `< 0.20`

## [4.0.0] - 2025-02-04

### Added

- Unify core and command-line packages into one
- Drop JavaScript support and get rid of JavaScript codebase
- CIP-0129 support added, affecting `cardano-address key hash` and `cardano-address script hash`
- CIP-0129 support with backward compatibility added, affecting `cardano-address key hash` and `cardano-address script hash`
- `scriptHashToText`, `scriptHashFromText` and `prettyErrScriptHashFromText` added to `Cardano.Address.Script`
- Simplify filenames by using a hashed prefix instead of the full mnemonic, enhancing portability).
- `hashKey` for Shelley style
- Key derivation support for DRep, CCCold and CCHot in accordance with [CIP-0105](https://github.com/cardano-foundation/CIPs/tree/master/CIP-0105). Also supported in CLI.
- Fix field for staking scripts in AddressInfo.
- Rename infoScriptHash field in AddressInfo to infoSpendingScriptHash.
- Get signing key and chain code from extended signing key via `cardano-address key private`
- Support for new environments `preview` and `preprod`.
- Supported derivation of root private key using second factor mnemonic or its base16/base64/plain text equivalent

## [3.12.0] - 2022-08-17

### Added

- Supported credential construction from key hashes in both payment and delegation credential. The construction scheme is also supported in CLI.

## [3.11.0] - 2022-06-21

### Added

- Compatibility with Aeson 2 library.

## [3.10.0] - 2022-05-26

### Added

- `cardano-address key walletid` support for Shared wallets.

## [3.9.0] - 2022-03-08

### Added

- Support for policy key derivation and hashing according to [CIP-1855](https://github.com/cardano-foundation/CIPs/tree/master/CIP-1855).

## [3.8.0] - 2022-02-11

### Added

- Adds the `cardano-address key walletid` command, which derives a
  [`cardano-wallet` wallet ID](https://input-output-hk.github.io/adrestia/cardano-wallet/design/WalletId)
  from a wallet key.

### Changed

- Several nodejs package dependencies updated according to `npm audit` and dependabot alerts.


## [3.7.0] - 2021-12-15

### Added

- Address type in address inspect command.


## [3.6.0] - 2021-09-08

### Changed

- Bech32 prefixes for shared account addresses were fixed to match the
  latest draft of [CIP-1854][].

[CIP-1854]: https://github.com/cardano-foundation/CIPs/blob/master/CIP-1854/CIP-1854.md


## [3.5.0] - 2021-06-28

### Added

- Initial release of a [NPM Package](https://www.npmjs.com/package/cardano-addresses)
  which uses the GHCJS build.

### Changed

- The supported compiler version is now GHC 8.10.4.

- Updated `validateScriptTemplate` and `validateScriptOfTemplate`
  functions for multi-signature wallets.


## [3.4.0] - 2021-04-30

### Added

- Added `Cardano.Address.Style.Shelley.eitherInspectAddress` function
  with stronger result and error types.

- Added `Cardano.Address.Style.Shared` module which defines a shared
  wallet style enabling multisig.

### Changed

- The constructors of `Cardano.Address.Style.Shelley.ErrInspectAddress`
  have changed.
  Any code which pattern matches on this type will need minor changes.

- A number of Bech32 prefixes were changed to account for CIP changes.
  The whole family of `*_shared_*` prefixes were introduced to accommodate
  newly added shared wallet style. In specific, there in no longer `script_vkh`
  but `addr_shared_vkh` and `stake_shared_vkh` to denote spending and stake
  verification key hashes, respectively.

- `KeyHash` now needs `KeyRole` values to be specified, except binary
  payload. It was needed change to enable differentiating between
  spending and stake key hashes.

### Removed

- Multisig related functions were deleted from `Cardano.Address.Style.Shelley` as they
  found a new place in `Cardano.Address.Style.Shared`.


## [3.3.0] - 2021-04-09

### Added

- The library now builds with ghcjs and passes tests running on nodejs.

- The `cardano-address inspect` command now includes bech32
  encodings. In the output, the JSON attribute will have a `_bech32`
  suffix. For example, `stake_key_hash_bech32`.

### Changed

- The `Index` type no longer has an `Enum` instance. Use
  `indexFromWord32` and `indexToWord32` instead.

- (Breaking change) The `Cardano.Address.bech32` function will now use
  the `addr_test` prefix instead of `addr`, if the given address is
  not a mainnet address.

### Removed

N/A


## [3.2.0] - 2020-01-22

### Added

- Added definition for 'Cosigner'.

- Added definition for 'ScriptTemplate', `ToJSON` and `FromJSON` instances added.

- Added validation of 'ScriptTemplate'.

- Added command-line for 'cardano-address script validate'

- Introduced 'foldScript' function.

### Changed

- Fixed `cardano-address --version` reporting.

- Added Ord instance for 'ScriptHash'.

- Extended script to account for ActiveFromSlot and ActiveUntilSlot, ie., introducing timelocks. `ToJSON` and `FromJSON` instances were updated. Also command-line supports
  timelocks now via 'active_from' and 'active_until`.

- Introduced Required and Recommended validation and adjusted the current one.

- Fixed cardano-address address bootstrap example in command-line help.

- Add missing crc32 integrity check when decoding Byron/Icarus addresses.

- Parametrized 'Script', and use it with 'ScriptHash' and 'Cosigner'.

- Better error reporting upon validation.

- Correcting cardano-address hash example in command-line help.

- Adding more examples to README.md

### Removed

N/A

## [3.1.0] - 2020-11-13

### Added

N/A

### Changed

- 'keyHashFromText' now works seamlessly with key, extended keys or key hashes. In case a key or extended key is given, the relevant part will be hashed on the fly. Said differently, it means that
  the command-line and the JSON instance for 'Script' works transparently with keys or key hashes.

- Fixed a bug with the `key hash` command which failed when provided with extended keys.

- The 'FromJSON' instance for 'Script' now runs the validation within the JSON parser, such that when the parser succeeds the resulting 'Script' is indeed valid.

- The 'FromJSON' instance for 'Script' is now much better at showing errors.

### Removed

N/A

## [3.0.0] - 2020-11-12

### Added

- Support for (multisig) scripts and script addresses in modules:
  - `Cardano.Address.Script`
  - `Cardano.Address.Script.Parser`

- Support for constructing scripts and script addresses via the command-line.

- Support for constructing rewards addresses via the library and command-line.

- New command for computing key and script hashes that are required in the construction of larger objects (e.g. addresses).

- Support for cabal build.

### Changed

- The command-line API no longer support multi-encoding (base16, bech32 and base58) but instead, enforces bech32 for keys and addresses, with specific human readable prefixes. It is still possible to easily go from base16-encoded data to bech32 by piping data through the [`bech32`](https://github.com/input-output-hk/bech32/) command-line.

- It is no longer possible to derive child keys to and from any path. Are only allowed:
   - root -> account
   - root -> address
   - account -> address
  This is reflected in the bech32 prefixes of the inputs and outputs.

- Allow constructing delegation addresses from a script. This works transparently from previous version of the command-line, but the command now also accepts script hashes as possible valid inputs.

### Removed

- No more `--legacy` option on the `key child` command. Which derivation scheme to use is now inferred from the bech32 prefixe used and the derivation path.

- `Cardano.Address.Errors` module. Errors data-types have been moved to their respective module `Cardano.Address.Styles.{Byron,Icarus,Shelley}`

- Anything related to Jormungandr in both the library and the command-line.

## [2.1.0] - 2020-09-29

### Added

- Added constructors to derive keys on the multisig role.
- Made the parser for `--network-tag` more user friendly by now accepting pre-defined keywords such as "mainnet" or "testnet".

### Changed

- Renamed `AccountingStyle` into `Role` to better capture the semantic of the 4th level in derivation paths.
- Made script hashes 28-byte long again, after this was fixed upstream in the Cardano ledger.

### Removed

N/A


## [2.0.0] - 2020-09-10

### Added

- Command-line interface `cardano-address` for managing recovery-phrases, keys and addresses.
- Support for Shelley-specific address types.
- Support for Jormungandr-specific address types.

### Changed

- Repository structure re-organized in two packages: core & command-line.

### Removed

N/A


## [1.0.0] - 2020-04-21

### Added

- 'Cardano.Mnemonic' module for mnemonic generation and manipulation.
- 'Cardano.Address' module for address creation, encoding and decoding.
- 'Cardano.Address.Derivation' module for primitives and abstractions regarding hierarchical derivation of credentials.
- 'Cardano.Address.Style.Byron' module implementing derivation primitives for 'Byron' addresses.
- 'Cardano.Address.Style.Icarus' module implementing derivation primitives for 'Icarus' addresses.

### Changed

N/A

### Removed

N/A
