---
sidebar_position: 2
title: Command-Line
---

## Command-Line

`cardano-addresses` comes with CLI for Linux, MacOS and Windows. See [releases](https://github.com/IntersectMBO/cardano-addresses/releases) to get respective pre-compiled binaries. There is also straightforward way to [build Docker image](#docker-image). The command-line is self explanatory by using `--help` on various commands and sub-commands.

> :bulb: Most commands read argument from the standard input. This prevent sensitive information from appearing into your shell history and, makes it easy to pipe commands!

### How to generate a recovery phrase (<strong>phrase.prv</strong>)

```console
cardano-address recovery-phrase generate --size 15 > phrase.prv
```
<pre>
exercise club noble adult miracle awkward problem olympic puppy private goddess piano fatal fashion vacuum
</pre>

```console
cardano-address recovery-phrase generate --size 15 --language en
```
<pre>
joke someone lesson napkin cloud crush cattle machine toddler auction until dumb nephew atom nest
</pre>

```console
cardano-address recovery-phrase generate --size 15 --language it
```
<pre>
tetro assoluto velcro cullato prassi perdonato rifugio esercito placebo zanna sogno mitezza valoroso neutrale pranzo
</pre>

```console
cardano-address recovery-phrase generate --size 15 --language fr
```
<pre>
maximal saisir gendarmerie gazon libre cinéma maigre sabre inexact brusque légal patience étude fable tronc
</pre>

```console
cardano-address recovery-phrase generate --size 15 --language es
```
<pre>
freno taza luz ciego votar tabla ilusión pomada rasgo droga alga ocio flúor resumen tiempo
</pre>

```console
cardano-address recovery-phrase generate --size 15 --language ja
```
<pre>
さつたば ようちえん せめる にさんかたんそ さめる おんだん ひんぱん いおん げどく ふいうち こうさい だんな もちろん のらねこ さつたば
</pre>

```console
cardano-address recovery-phrase generate --size 15 --language ko
```
<pre>
번역 자연 수건 확인 양념 가장 운동 장점主人 망원경 전자 한문 대응 진료 시즌
</pre>

### How to generate a root private key (<strong>root.xsk</strong>)

```console
cardano-address key from-recovery-phrase Shelley < phrase.prv > root.xsk
```
<pre>
root_xsk1hqzfzrgskgnpwskxxrv5khs7ess82ecy8za9l5ef7e0afd2849p3zryje8chk39nxtva0sww5me3pzkej4rvd5cae3q3v8eu7556n6pdrp4fdu8nsglynpmcppxxvfdyzdz5gfq3fefjepxhvqspmuyvmvqg8983
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-hex
```
<pre>
Please enter a [9, 12, 15, 18, 21, 24] word mnemonic:

exercise club noble adult miracle awkward problem olympic puppy private goddess piano fatal fashion vacuum
Please enter hex-encoded passphrase:

root_xsk1hqzfzrgskgnpwskxxrv5khs7ess82ecy8za9l5ef7e0afd2849p3zryje8chk39nxtva0sww5me3pzkej4rvd5cae3q3v8eu7556n6pdrp4fdu8nsglynpmcppxxvfdyzdz5gfq3fefjepxhvqspmuyvmvqg8983
</pre>

> :information_source: Notice the `root_xsk` prefix to identify a root extended signing (private) key.

### How to generate a root private key with passphrase (<strong>root.xsk</strong>)

```console
cardano-address recovery-phrase generate --size 9 > sndfactor.prv
```
<pre>
swing payment diagram happy chimney mammal flip become lyrics
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-mnemonic
```
<pre>
swing payment diagram happy chimney mammal flip become lyrics
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-mnemonic
```
<pre>
Please enter a [9, 12, 15, 18, 21, 24] word mnemonic:

exercise club noble adult miracle awkward problem olympic puppy private goddess piano fatal fashion vacuum
Please enter a 9–12 word second factor:
swing payment diagram happy chimney mammal flip become lyrics
root_xsk1jqx0xpke7de69ceyk20tdl9rq7nsava7cfnyeu42yqum8usnpppwmsxn2qsfj0nn2ur2kuq0kmrll67ryvkdhd6pgpsls6s6qx7hlyv6uqt0907t73eflkpw3xz45lcg5fsh6dunfk56j08jslh6x6rttspfny8c
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-mnemonic --sensitive
```
<pre>
Please enter a [9, 12, 15, 18, 21, 24] word mnemonic:
**********************************************************************************************************
Please enter a 9–12 word second factor:
************************************************************
root_xsk1jqx0xpke7de69ceyk20tdl9rq7nsava7cfnyeu42yqum8usnpppwmsxn2qsfj0nn2ur2kuq0kmrll67ryvkdhd6pgpsls6s6qx7hlyv6uqt0907t73eflkpw3xz45lcg5fsh6dunfk56j08jslh6x6rttspfny8c
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-mnemonic --silent
```
<pre>
Please enter a [9, 12, 15, 18, 21, 24] word mnemonic:

Please enter a 9–12 word second factor:

root_xsk1jqx0xpke7de69ceyk20tdl9rq7nsava7cfnyeu42yqum8usnpppwmsxn2qsfj0nn2ur2kuq0kmrll67ryvkdhd6pgpsls6s6qx7hlyv6uqt0907t73eflkpw3xz45lcg5fsh6dunfk56j08jslh6x6rttspfny8c
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-mnemonic --from-file "./sndfactor.prv" < phrase.prv
```
<pre>
root_xsk1jqx0xpke7de69ceyk20tdl9rq7nsava7cfnyeu42yqum8usnpppwmsxn2qsfj0nn2ur2kuq0kmrll67ryvkdhd6pgpsls6s6qx7hlyv6uqt0907t73eflkpw3xz45lcg5fsh6dunfk56j08jslh6x6rttspfny8c
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-hex
```
<pre>
root_xsk1jqx0xpke7de69ceyk20tdl9rq7nsava7cfnyeu42yqum8usnpppwmsxn2qsfj0nn2ur2kuq0kmrll67ryvkdhd6pgpsls6s6qx7hlyv6uqt0907t73eflkpw3xz45lcg5fsh6dunfk56j08jslh6x6rttspfny8c
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-hex
```
<pre>
Please enter a [9, 12, 15, 18, 21, 24] word mnemonic:

exercise club noble adult miracle awkward problem olympic puppy private goddess piano fatal fashion vacuum
Please enter hex-encoded passphrase:
dc1434f3b472810d56409f85
root_xsk1jqx0xpke7de69ceyk20tdl9rq7nsava7cfnyeu42yqum8usnpppwmsxn2qsfj0nn2ur2kuq0kmrll67ryvkdhd6pgpsls6s6qx7hlyv6uqt0907t73eflkpw3xz45lcg5fsh6dunfk56j08jslh6x6rttspfny8c

echo "dc1434f3b472810d56409f85" > base16.prv
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-hex --from-file "./base16.prv" < phrase.prv
```
<pre>
root_xsk1jqx0xpke7de69ceyk20tdl9rq7nsava7cfnyeu42yqum8usnpppwmsxn2qsfj0nn2ur2kuq0kmrll67ryvkdhd6pgpsls6s6qx7hlyv6uqt0907t73eflkpw3xz45lcg5fsh6dunfk56j08jslh6x6rttspfny8c
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-base64
```
<pre>
root_xsk1jqx0xpke7de69ceyk20tdl9rq7nsava7cfnyeu42yqum8usnpppwmsxn2qsfj0nn2ur2kuq0kmrll67ryvkdhd6pgpsls6s6qx7hlyv6uqt0907t73eflkpw3xz45lcg5fsh6dunfk56j08jslh6x6rttspfny8c
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-base64
```
<pre>
Please enter a [9, 12, 15, 18, 21, 24] word mnemonic:
exercise club noble adult miracle awkward problem olympic puppy private goddess piano fatal fashion vacuum

Please enter base64-encoded passphrase:
3BQ087RygQ1WQJ+F
root_xsk1jqx0xpke7de69ceyk20tdl9rq7nsava7cfnyeu42yqum8usnpppwmsxn2qsfj0nn2ur2kuq0kmrll67ryvkdhd6pgpsls6s6qx7hlyv6uqt0907t73eflkpw3xz45lcg5fsh6dunfk56j08jslh6x6rttspfny8c

echo "3BQ087RygQ1WQJ+F" > base64.prv
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-base64 --from-file "./base64.prv" < phrase.prv
```
<pre>
root_xsk1jqx0xpke7de69ceyk20tdl9rq7nsava7cfnyeu42yqum8usnpppwmsxn2qsfj0nn2ur2kuq0kmrll67ryvkdhd6pgpsls6s6qx7hlyv6uqt0907t73eflkpw3xz45lcg5fsh6dunfk56j08jslh6x6rttspfny8c
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-octets
```
<pre>
root_xsk1jqx0xpke7de69ceyk20tdl9rq7nsava7cfnyeu42yqum8usnpppwmsxn2qsfj0nn2ur2kuq0kmrll67ryvkdhd6pgpsls6s6qx7hlyv6uqt0907t73eflkpw3xz45lcg5fsh6dunfk56j08jslh6x6rttspfny8c
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-octets
```
<pre>
Please enter a [9, 12, 15, 18, 21, 24] word mnemonic:
exercise club noble adult miracle awkward problem olympic puppy private goddess piano fatal fashion vacuum
Please enter passphrase in the form of octet array:
[220,20,52,243,180,114,129,13,86,64,159,133]
root_xsk1jqx0xpke7de69ceyk20tdl9rq7nsava7cfnyeu42yqum8usnpppwmsxn2qsfj0nn2ur2kuq0kmrll67ryvkdhd6pgpsls6s6qx7hlyv6uqt0907t73eflkpw3xz45lcg5fsh6dunfk56j08jslh6x6rttspfny8c

echo "[220,20,52,243,180,114,129,13,86,64,159,133]" > octets.prv
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-octets --from-file "./octets.prv" < phrase.prv
```
<pre>
root_xsk1jqx0xpke7de69ceyk20tdl9rq7nsava7cfnyeu42yqum8usnpppwmsxn2qsfj0nn2ur2kuq0kmrll67ryvkdhd6pgpsls6s6qx7hlyv6uqt0907t73eflkpw3xz45lcg5fsh6dunfk56j08jslh6x6rttspfny8c
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-utf8
```
<pre>
root_xsk1jqx0xpke7de69ceyk20tdl9rq7nsava7cfnyeu42yqum8usnpppwmsxn2qsfj0nn2ur2kuq0kmrll67ryvkdhd6pgpsls6s6qx7hlyv6uqt0907t73eflkpw3xz45lcg5fsh6dunfk56j08jslh6x6rttspfny8c
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-utf8
```
<pre>
Please enter a [9, 12, 15, 18, 21, 24] word mnemonic:

exercise club noble adult miracle awkward problem olympic puppy private goddess piano fatal fashion vacuum
Please enter utf8-encoded passphrase:
my secret passphrase
root_xsk1aq5jduvnx7s6a4wl845jggvnhey5agqjv55dsexsx43np59pse0u4yfxpdfecz9h95jwecduqpt7zlk97j9mprmvjcfeyrcu9nyagpjq6k5cxpnwve5pj3cu24m9my94xtrqvzrlmu0893guffzazyk95cvprwzp
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase ""
```
<pre>
Please enter a [9, 12, 15, 18, 21, 24] word mnemonic:
exercise club noble adult miracle awkward problem olympic puppy private goddess piano fatal fashion vacuum
Please enter utf8-encoded passphrase:
my secret passphrase
root_xsk1aq5jduvnx7s6a4wl845jggvnhey5agqjv55dsexsx43np59pse0u4yfxpdfecz9h95jwecduqpt7zlk97j9mprmvjcfeyrcu9nyagpjq6k5cxpnwve5pj3cu24m9my94xtrqvzrlmu0893guffzazyk95cvprwzp

echo "my secret passphrase" > utf8.prv
</pre>

```console
cardano-address key from-recovery-phrase Shelley --passphrase from-utf8 --from-file "./utf8.prv" < phrase.prv
```
<pre>
root_xsk1aq5jduvnx7s6a4wl845jggvnhey5agqjv55dsexsx43np59pse0u4yfxpdfecz9h95jwecduqpt7zlk97j9mprmvjcfeyrcu9nyagpjq6k5cxpnwve5pj3cu24m9my94xtrqvzrlmu0893guffzazyk95cvprwzp
</pre>

```haskell
λ> let (Right m) = mkSomeMnemonic @'[ 9 ] ["swing", "payment", "diagram", "happy", "chimney", "mammal", "flip", "become", "lyrics"]
λ> m
SomeMnemonic (Mnemonic {mnemonicToEntropy = Entropy {entropyRaw = "\220\DC44\243\180r\129\rV@\159\133", entropyChecksum = Checksum 3}, mnemonicToSentence = MnemonicSentence {mnemonicSentenceToListN = [WordIndex {unWordIndex = Offset 1760},WordIndex {unWordIndex = Offset 1293},WordIndex {unWordIndex = Offset 487},WordIndex {unWordIndex = Offset 839},WordIndex {unWordIndex = Offset 320},WordIndex {unWordIndex = Offset 1077},WordIndex {unWordIndex = Offset 712},WordIndex {unWordIndex = Offset 159},WordIndex {unWordIndex = Offset 1067}]}})
λ> let bytes = BA.convert $ someMnemonicToBytes m :: ByteString

λ> bytes
"\220\DC44\243\180r\129\rV@\159\133"
λ> encode EBase16 bytes
"dc1434f3b472810d56409f85"
λ> decodeUtf8 $ convertToBase Base64 bytes
"3BQ087RygQ1WQJ+F"
λ> BS.unpack byte
[220,20,52,243,180,114,129,13,86,64,159,133]
```

> :information_source: Notice the `root_xsk` prefix to identify a root extended signing (private) key.


### How to generate a wallet id based on extended root or account keys (<strong>phrase.prv</strong>)

```console
cat root.xsk
```
<pre>
root_xsk1hqzfzrgskgnpwskxxrv5khs7ess82ecy8za9l5ef7e0afd2849p3zryje8chk39nxtva0sww5me3pzkej4rvd5cae3q3v8eu7556n6pdrp4fdu8nsglynpmcppxxvfdyzdz5gfq3fefjepxhvqspmuyvmvqg8983
</pre>

```console
cardano-address key walletid < root.xsk
```

<pre>
163ea20ad0611e4815a61c44bb32c82a81538999
</pre>

```console
cardano-address key public --with-chain-code < root.xsk | cardano-address key walletid
```

<pre>
163ea20ad0611e4815a61c44bb32c82a81538999
</pre>

```console
cardano-address key child 1852H/1815H/0H < root.xsk > acct.xsk
cat acct.xsk
```
<pre>
acct_xsk15ztha8ws7qjze5vmdkwqh0ddzvtlgstkg79swazhc5lxns2849plr3msjx082mcmd9hc24ujczk2cjnjwrcz4tjaucw9jqf8h5yc7d84rac0zdckkuhazpam0kleg4sq52ph3e0wn98a64hr8g5cpmh9zqpwtrhy
</pre>

> :information_source: Derivation paths support both the legacy `H` suffix and the **standard-compliant** single-quote (`'`) suffix for hardened indexes. An optional `m/` prefix can be used to denote absolute derivation from the master key. The following commands are all equivalent and produce the same key:
>
> ```console
> cardano-address key child 1852H/1815H/0H < root.xsk > acct.xsk
> cardano-address key child m/1852'/1815'/0' < root.xsk > acct.xsk
> cardano-address key child 1852'/1815'/0' < root.xsk > acct.xsk
> cardano-address key child m/1852H/1815'/0H < root.xsk > acct.xsk
> ```

```console
cardano-address key walletid < acct.xsk
```
<pre>
15fd6c2130b0758ec7995bf9771d2a6602417c39
</pre>

```console
cardano-address key public --with-chain-code < acct.xsk | cardano-address key walletid
```
<pre>
15fd6c2130b0758ec7995bf9771d2a6602417c39
</pre>

### How to generate a wallet id based on account keys of shared wallet (<strong>phrase.prv</strong>)

```console
cardano-address key from-recovery-phrase Shared < phrase.prv > root.shared_xsk
```
<pre>
root_shared_xsk1hqzfzrgskgnpwskxxrv5khs7ess82ecy8za9l5ef7e0afd2849p3zryje8chk39nxtva0sww5me3pzkej4rvd5cae3q3v8eu7556n6pdrp4fdu8nsglynpmcppxxvfdyzdz5gfq3fefjepxhvqspmuyvmvzteqlc
</pre>

```console
cardano-address key child 1854H/1815H/0H < root.shared_xsk > acct.shared_xsk
```
<pre>
acct_shared_xsk14zh0kh0geaz9qpxv6q0n5upq8ux4n97u2gyl69mnhan74w6849pa3hj2p40xg0nugw8tzqu5eynzjunay6tffru9wdjank0phsfuc7vngjsmtktel05g6mx555tw8nxr8rpn2gac6km5plu9mwqsz54rfyhwd7pd
</pre>

```console
cardano-address key walletid < acct.shared_xsk
```
<pre>
user error (shared wallet needs to have at least spending script specified)
</pre>

```console
cardano-address key walletid --spending "cosigner#0" < acct.shared_xsk
```
<pre>
185d3582fc4892c4528614210b13e9a775dd7d02
</pre>

```console
cardano-address key public --with-chain-code < acct.shared_xsk | cardano-address key walletid --spending "cosigner#0"
```
<pre>
185d3582fc4892c4528614210b13e9a775dd7d02
</pre>

```console
cardano-address key walletid --spending "all [cosigner#0, active_until 1000]" < acct.shared_xsk
```
<pre>
42ecb214586dcbcb593688fb081784fa0aebb2c0
</pre>

```console
cardano-address key walletid --spending "all [cosigner#0, active_until 1000]" --staking "cosigner#1" < acct.shared_xsk
```
<pre>
12dc98557a4c5aa00575c5d1f0dbfa3837261e32
</pre>


### How to generate a private policy key (<strong>policy.xsk</strong>), a public policy key (<strong>policy.vk</strong>) and its hash (<strong>policy.vkh</strong>)

```console
cardano-address key child 1855H/1815H/0H < root.xsk > policy.xsk
```
<pre>
policy_xsk1hr47zvxgzeeutgq50r965ygwxys86cwp8wdjqftlhan8mw6849pus6vc50dznjs5vkyjcz9usl6964u6nha88slrh8hyex74xnlfehcrkp80cp8wgzkqh22dzy7c48ekhhvvf2zz8hqakjwgfzgrjq5lx538et75
</pre>

```console
cardano-address key child 1855H/1815H/0H < root.xsk | cardano-address key public --with-chain-code > policy.xvk
```
<pre>
policy_xvk1e9ngmlhcwhszwyuxwc7anwk6tvzwndldz7j262rvfpd049tq74mq8vzwlszwus9vpw556yfa320nd0wccj5yy0wpmdyusjys8ypf7dgaauf0m
</pre>

```console
cardano-address key child 1855H/1815H/0H < root.xsk | cardano-address key public --without-chain-code > policy.vk
```
<pre>
policy_vk1e9ngmlhcwhszwyuxwc7anwk6tvzwndldz7j262rvfpd049tq74mq0ylkrs
</pre>

```console
cardano-address key hash < policy.xvk
```
<pre>
policy_vkh1qpc9xly4lc7yt98gcf59kdcqcss6dda4u9g72e775yxpxeypamc
</pre>

```console
cardano-address key hash < policy.vk
```
<pre>
policy_vkh1qpc9xly4lc7yt98gcf59kdcqcss6dda4u9g72e775yxpxeypamc
</pre>

```console
cardano-address key hash < policy.vk | bech32
```
<pre>
0070537c95fe3c4594e8c2685b3700c421a6b7b5e151e567dea10c13
</pre>

> :information_source: The last segment in the path is the key index and can be incremented up to `2^31-1` to derive more keys.


### How to generate a payment verification key (<strong>addr.xvk</strong>)

```console
cardano-address key child 1852H/1815H/0H/0/0 < root.xsk | cardano-address key public --with-chain-code > addr.xvk
```
<pre>
addr_xvk1grvg8qzmkmw2n0dm4pd0h3j4dv6yglyammyp733eyj629dc3z28v6wk22nfmru6xz0vl2s3y5xndyd57fu70hrt84c6zkvlwx6fdl7ct9j7yc
</pre>

> :information_source: The last segment in the path is the key index and can be incremented up to `2^31-1` to derive more keys.


### How to generate an extended stake verification key (<strong>stake.xvk</strong>)

```console
cardano-address key child 1852H/1815H/0H/2/0 < root.xsk | cardano-address key public --with-chain-code > stake.xvk
```
<pre>
stake_xvk1658atzttunamzn80204khrg0qfdk5nvmrutlmmpg7xlsyaggwa7h9z4smmeqsvs67qhyqmc2lqa0vy36rf2la74ym8a5p93zp4qtpuq6ky3ve
</pre>

> :information_source: The last segment in the path is the key index and can be incremented up to `2^31-1` to derive more keys.


### How to generate a non-extended stake verification key (<strong>stake.vk</strong>)

```console
cardano-address key child 1852H/1815H/0H/2/0 < root.xsk | cardano-address key public --without-chain-code > stake.vk
```
<pre>
stake_vk1658atzttunamzn80204khrg0qfdk5nvmrutlmmpg7xlsyaggwa7sg87an2
</pre>

> :information_source: The last segment in the path is the key index and can be incremented up to `2^31-1` to derive more keys.


### How to generate a hash for payment verification key (<strong>addr.xvk</strong>)

```console
cardano-address key child 1852H/1815H/0H/0/0 < root.xsk | cardano-address key public --with-chain-code > addr.xvk
```
<pre>
addr_xvk1grvg8qzmkmw2n0dm4pd0h3j4dv6yglyammyp733eyj629dc3z28v6wk22nfmru6xz0vl2s3y5xndyd57fu70hrt84c6zkvlwx6fdl7ct9j7yc
</pre>

```console
cardano-address key hash < addr.xvk
```
<pre>
addr_vkh12j28hnmtwcp3n08vy58vyf0arnnrhtavu3lrfdztw0j0jng3d6v
</pre>

```console
cardano-address key hash < addr.xvk | bech32
```
<pre>
54947bcf6b760319bcec250ec225fd1ce63baface47e34b44b73e4f9
</pre>

> :information_source: The hashing is available for both stake and payment verification keys. Hex encoding can be achieved by redirecting to `bech32` tool.
>
> :information_source: `key hash` also accepts raw base16 and base58 input (a 32-byte verification key, optionally extended with a 32-byte chain code). As the bech32 human-readable prefix carries the key role, raw input yields a base16-encoded hash.


### How to generate a payment address from an extended payment key (<strong>payment.addr</strong>)

```console
cardano-address address payment --network-tag testnet < addr.xvk > payment.addr
```
<pre>
addr_test1vp2fg770ddmqxxduasjsas39l5wwvwa04nj8ud95fde7f7guscp6v
</pre>

### How to generate a payment address from a non-extended payment key (<strong>payment.addr</strong>)

```console
cardano-address key child 1852H/1815H/0H/0/0 < root.xsk | cardano-address key public --without-chain-code > addr.vk
```
<pre>
addr_vk1grvg8qzmkmw2n0dm4pd0h3j4dv6yglyammyp733eyj629dc3z28qwq4y73
</pre>

```console
cardano-address address payment --network-tag testnet < addr.vk > payment.addr
```
<pre>
addr_test1vp2fg770ddmqxxduasjsas39l5wwvwa04nj8ud95fde7f7guscp6v
</pre>


### How to generate a payment address from a payment key hash (<strong>payment.addr</strong>)

```console
cardano-address key hash < addr.xvk > addr.vkh
```
<pre>
addr_vkh12j28hnmtwcp3n08vy58vyf0arnnrhtavu3lrfdztw0j0jng3d6v
</pre>

```console
cardano-address address payment --network-tag testnet < addr.vkh > payment.addr
```
<pre>
addr_test1vp2fg770ddmqxxduasjsas39l5wwvwa04nj8ud95fde7f7guscp6v
</pre>

### How to generate a delegated payment address, i.e. base address, from an extended stake key (<strong>base.addr</strong>)

```console
cardano-address address delegation $(cat stake.xvk) < payment.addr > base.addr
```
<pre>
addr_test1qp2fg770ddmqxxduasjsas39l5wwvwa04nj8ud95fde7f70k6tew7wrnx0s4465nx05ajz890g44z0kx6a3gsnms4c4qq8ve0n
</pre>

### How to generate a delegated payment address, i.e. base address, from a non-extended stake key (<strong>base.addr</strong>)

```console
cardano-address key child 1852H/1815H/0H/2/0 < root.xsk | cardano-address key public --without-chain-code > stake.vk
```
<pre>
stake_vk1658atzttunamzn80204khrg0qfdk5nvmrutlmmpg7xlsyaggwa7sg87an2
</pre>

```console
cardano-address address delegation $(cat stake.vk) < payment.addr > base.addr
```
<pre>
addr_test1qp2fg770ddmqxxduasjsas39l5wwvwa04nj8ud95fde7f70k6tew7wrnx0s4465nx05ajz890g44z0kx6a3gsnms4c4qq8ve0n
</pre>

### How to generate a delegated payment address, i.e. base address, from a stake key hash (<strong>base.addr</strong>)

```console
cardano-address key hash < stake.xvk > stake.vkh
```
<pre>
stake_vkh17mf09mecwve7zkh2jve7nkggu4azk5f7cmtk9zz0wzhz5efq2w6
</pre>

```console
cardano-address address delegation $(cat stake.vkh) < payment.addr > base.addr
```
<pre>
addr_test1qp2fg770ddmqxxduasjsas39l5wwvwa04nj8ud95fde7f70k6tew7wrnx0s4465nx05ajz890g44z0kx6a3gsnms4c4qq8ve0n
</pre>

### How to generate a stake address from an extended stake key (<strong>stake.addr</strong>)

```console
cardano-address address stake --network-tag testnet < stake.xvk > stake.addr
```
<pre>
stake_test1urmd9uh08pen8c26a2fn86weprjh52638mrdwc5gfac2u2s25zpat
</pre>

### How to generate a stake address from a non-extended stake key (<strong>stake.addr</strong>)

```console
cardano-address address stake --network-tag testnet < stake.vk > stake.addr
```
<pre>
stake_test1urmd9uh08pen8c26a2fn86weprjh52638mrdwc5gfac2u2s25zpat
</pre>

### How to generate a stake address from a stake key hash (<strong>stake.addr</strong>)

```console
cardano-address key hash < stake.xvk > stake.vkh
```
<pre>
stake_vkh17mf09mecwve7zkh2jve7nkggu4azk5f7cmtk9zz0wzhz5efq2w6
</pre>

```console
cardano-address address stake --network-tag testnet < stake.vkh > stake.addr
```
<pre>
stake_test1urmd9uh08pen8c26a2fn86weprjh52638mrdwc5gfac2u2s25zpat
</pre>

### How to inspect address

```console
echo addr_test1vp2fg770ddmqxxduasjsas39l5wwvwa04nj8ud95fde7f7guscp6v | cardano-address address inspect
```
<pre>
\{
    "address_style": "Shelley",
    "address_type": 6,
    "address_type_name": "enterprise",
    "network_name": "testnet",
    "network_tag": 0,
    "spending_key_hash": "54947bcf6b760319bcec250ec225fd1ce63baface47e34b44b73e4f9",
    "spending_key_hash_bech32": "addr_vkh12j28hnmtwcp3n08vy58vyf0arnnrhtavu3lrfdztw0j0jng3d6v",
    "stake_reference": "none"
\}
</pre>

```console
echo addr_test1qp2fg770ddmqxxduasjsas39l5wwvwa04nj8ud95fde7f70k6tew7wrnx0s4465nx05ajz890g44z0kx6a3gsnms4c4qq8ve0n | cardano-address address inspect
```
<pre>
\{
    "address_style": "Shelley",
    "address_type": 0,
    "address_type_name": "base",
    "network_name": "testnet",
    "network_tag": 0,
    "spending_key_hash": "54947bcf6b760319bcec250ec225fd1ce63baface47e34b44b73e4f9",
    "spending_key_hash_bech32": "addr_vkh12j28hnmtwcp3n08vy58vyf0arnnrhtavu3lrfdztw0j0jng3d6v",
    "stake_key_hash": "f6d2f2ef387333e15aea9333e9d908e57a2b513ec6d762884f70ae2a",
    "stake_key_hash_bech32": "stake_vkh17mf09mecwve7zkh2jve7nkggu4azk5f7cmtk9zz0wzhz5efq2w6",
    "stake_reference": "by value"
\}
</pre>

### How to discover addresses and credentials for an account

The `address discover` command derives a contiguous batch of payment addresses
(external and internal) plus the account's stake, DRep and committee credentials.
It reads an extended account key (`acct_xvk` / `acct_xsk`) or an extended root
key (`root_xsk`) from stdin. When a root key is supplied, the default account
(index `0H`) is derived automatically.

```console
cardano-address key child 1852H/1815H/0H < root.xsk | cardano-address key public --with-chain-code > acct.xvk
```
<pre>
acct_xvk1eame4ge0x5yrwpuqs5eyw89kfmjpgfkfh02xzdx6c2k9k2swcr5clf0u634tm82x6nv2j750x3j7938g70ya4k0lv6pr59s7etw2vpqgfmule
</pre>

```console
cardano-address address discover --gap 1 --type base --network-tag testnet < acct.xvk
```
<pre>
payment_external	0	addr_test1qz2fxv2umyhttkxyxp8x0dlpdt3k6cwng5pxj3jhsydzer3jcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwq2ytjqp
payment_internal	0	addr_test1qz4kjk0as0x7ptt54l6cnfyzejqg22cku0qhqx6al4g2xepjcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwq5hxe5g
stake_credential	0	stake_vkh1xtrj35uxrctye2egew8sqezgzwwg796ql7uw02572gedc78jpfa
drep_credential	0	drep1y2jmg4g450lced7q9n34rq6d5vjwkm0ugx6h0894u6ur92s9txn3a
committee_cold_credential	0	cc_cold1ztl0h9vka4ns45kfj7xh3ljwkd46yn9m5znzlfxd6rpdeagw6p59q
committee_hot_credential	0	cc_hot1qtmd98q0w9jdxasse0m8kyn2nya7kf9qwmgx20cl5p543rcdtr4dz
</pre>

```console
cardano-address address discover --gap 10 --type base --network-tag testnet < acct.xvk
```
<pre>
payment_external	0	addr_test1qz2fxv2umyhttkxyxp8x0dlpdt3k6cwng5pxj3jhsydzer3jcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwq2ytjqp
payment_external	1	addr_test1qz7svwszky8gcmhrfza7a89z9u0dfzd3l7h23sqlc5yml7ejcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqcqrvr0
payment_external	2	addr_test1qqzskpaaaltpg55h2fyegc8w2adqufrx9qg4cnhzdcjykmfjcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqax7a8w
payment_external	3	addr_test1qzraw59pvh4247hvkjetwggfc2f6yxzretaakpygla4xmdpjcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqfzseq8
payment_external	4	addr_test1qzucwtxqxesxm4ncch8he08vlv5d98ethkthx8uqwgqzpgfjcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqxm376j
payment_external	5	addr_test1qpy62t8ryk2rh4gku7lffelfaj5awqf58e9exmaj39c90mfjcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwq94gpgw
payment_external	6	addr_test1qqefdrhl8g3fpqu9tapc7x0yqzhd32g68t2wekpy6uk7t63jcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqsvk3k7
payment_external	7	addr_test1qr035mzgl7kw8d8lepg2qwjje4k8vsrqmayrncm5tjasw0ejcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwq4arazg
payment_external	8	addr_test1qzhaw3tl8ntzsp4ptrkme0xew4pd0740u05kjw8ws2d5vrejcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqhjxemt
payment_external	9	addr_test1qp5entk6mykeayh95dd369mjyzg5f2c0ys9gmtknr06spupjcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqjempj9
payment_internal	0	addr_test1qz4kjk0as0x7ptt54l6cnfyzejqg22cku0qhqx6al4g2xepjcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwq5hxe5g
payment_internal	1	addr_test1qpawmm2zyzryms0kmcew65shsty2hswh4z3gqhlupjgl0wejcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqjp7aj5
payment_internal	2	addr_test1qryfmlsjmlntutwnyceaxq6xn8nq8vfrn2nw4ckgmvls7dfjcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqp8r7y7
payment_internal	3	addr_test1qpmlksjdvcazqygmwa39zqnh4e4qgtqym042j5hhjm7klp3jcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqdf8zl8
payment_internal	4	addr_test1qrc63lfjxngz3z9arr5q5l6ud2m2fd7ujywfwezmlqmd7upjcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqztapg2
payment_internal	5	addr_test1qqxn0s8jn928mw9jghwp9thstndwm5edy8yzxu4emg80pj3jcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwq27mshg
payment_internal	6	addr_test1qzvgwl3zq88kcle6z8pwhcz4ygms0nhvjfrzesnpy5v554ejcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwq324xfk
payment_internal	7	addr_test1qr6xlehs4xm7glugg904n4jlvcay0m4cavnn84z3afqhzzfjcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqjzg6ty
payment_internal	8	addr_test1qqcg3hktezdyqk600e2vgnxmm0rx8jq54c5c5du4jepcalfjcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqtg2ufw
payment_internal	9	addr_test1qrvwtn8ptl7x2vntycgzaaxyyhx4f0cct2mwetya6836exfjcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqmh5vul
stake_credential	0	stake_vkh1xtrj35uxrctye2egew8sqezgzwwg796ql7uw02572gedc78jpfa
drep_credential	0	drep1y2jmg4g450lced7q9n34rq6d5vjwkm0ugx6h0894u6ur92s9txn3a
committee_cold_credential	0	cc_cold1ztl0h9vka4ns45kfj7xh3ljwkd46yn9m5znzlfxd6rpdeagw6p59q
committee_hot_credential	0	cc_hot1qtmd98q0w9jdxasse0m8kyn2nya7kf9qwmgx20cl5p543rcdtr4dz
</pre>

```console
cardano-address address discover --from 5 --gap 5 --type base --network-tag testnet < acct.xvk
```
<pre>
payment_external	5	addr_test1qpy62t8ryk2rh4gku7lffelfaj5awqf58e9exmaj39c90mfjcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwq94gpgw
payment_external	6	addr_test1qqefdrhl8g3fpqu9tapc7x0yqzhd32g68t2wekpy6uk7t63jcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqsvk3k7
payment_external	7	addr_test1qr035mzgl7kw8d8lepg2qwjje4k8vsrqmayrncm5tjasw0ejcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwq4arazg
payment_external	8	addr_test1qzhaw3tl8ntzsp4ptrkme0xew4pd0740u05kjw8ws2d5vrejcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqhjxemt
payment_external	9	addr_test1qp5entk6mykeayh95dd369mjyzg5f2c0ys9gmtknr06spupjcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqjempj9
payment_internal	5	addr_test1qqxn0s8jn928mw9jghwp9thstndwm5edy8yzxu4emg80pj3jcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwq27mshg
payment_internal	6	addr_test1qzvgwl3zq88kcle6z8pwhcz4ygms0nhvjfrzesnpy5v554ejcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwq324xfk
payment_internal	7	addr_test1qr6xlehs4xm7glugg904n4jlvcay0m4cavnn84z3afqhzzfjcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqjzg6ty
payment_internal	8	addr_test1qqcg3hktezdyqk600e2vgnxmm0rx8jq54c5c5du4jepcalfjcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqtg2ufw
payment_internal	9	addr_test1qrvwtn8ptl7x2vntycgzaaxyyhx4f0cct2mwetya6836exfjcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwqmh5vul
stake_credential	0	stake_vkh1xtrj35uxrctye2egew8sqezgzwwg796ql7uw02572gedc78jpfa
drep_credential	0	drep1y2jmg4g450lced7q9n34rq6d5vjwkm0ugx6h0894u6ur92s9txn3a
committee_cold_credential	0	cc_cold1ztl0h9vka4ns45kfj7xh3ljwkd46yn9m5znzlfxd6rpdeagw6p59q
committee_hot_credential	0	cc_hot1qtmd98q0w9jdxasse0m8kyn2nya7kf9qwmgx20cl5p543rcdtr4dz
</pre>

Use `--json` to emit a JSON document instead of tab-separated values. The
`--from` option changes the soft index where payment derivation starts.

> :information_source: `--gap` controls how many consecutive payment indices are
> produced for both the external and internal chains. Credentials are always
> derived once at index 0.

Details about possible address types are following (refer also to [cddl](https://github.com/input-output-hk/cardano-ledger/blob/master/eras/alonzo/test-suite/cddl-files/alonzo.cddl) )
| address_type | binary prefix  |   Meaning                                                |
| ------------ |:--------------:|:--------------------------------------------------------:|
|      0       |  0000          |   base address: keyhash28,keyhash28                      |
|      1       |  0001          |   base address: scripthash28,keyhash28                   |
|      2       |  0010          |   base address: keyhash28,scripthash28                   |
|      3       |  0011          |   base address: scripthash28,scripthash28                |
|      4       |  0100          |   pointer address: keyhash28, 3 variable length uint     |
|      5       |  0101          |   pointer address: scripthash28, 3 variable length uint  |
|      6       |  0110          |   enterprise address: keyhash28                          |
|      7       |  0111          |   enterprise address: scripthash28                       |
|      8       |  1000          |   byron/icarus                                           |
|      14      |  1110          |   reward account: keyhash28                              |
|      15      |  1111          |   reward account: scripthash28                           |

Note: In addition to the numeric `address_type`, the command outputs a
human-readable `address_type_name` (`base`, `pointer`, `enterprise`, `reward`,
`byron` or `icarus`) and a `network_name`. `network_name` is `mainnet` or
`testnet` for Shelley addresses, the well-known network keyword for Byron and
Icarus addresses, and `null` when the address carries no network tag.
Byron and Icarus addresses also include `byron_address_type`, the type encoded
in the address payload: `0` for verification keys and `2` for redeem keys.
The legacy script type (`1`) and unknown types are rejected, matching the
ledger's decoding.



### How to generate a payment verification key for shared wallet (<strong>addr_shared.vk</strong>, <strong>stake_shared.vk</strong>)

Let's generate extended root private key for shared style:

``` console
cardano-address key from-recovery-phrase Shared < phrase.prv > root_shared.xsk
```
<pre>
root_shared_xsk1hqzfzrgskgnpwskxxrv5khs7ess82ecy8za9l5ef7e0afd2849p3zryje8chk39nxtva0sww5me3pzkej4rvd5cae3q3v8eu7556n6pdrp4fdu8nsglynpmcppxxvfdyzdz5gfq3fefjepxhvqspmuyvmvzteqlc
</pre>

Now generate payment verification key (`role=0` is used). Please note that purpose `1854H` is used for multisig.

```console
cardano-address key child 1854H/1815H/0H/0/0 < root_shared.xsk | cardano-address key public --without-chain-code > addr_shared.vk
```
<pre>
addr_shared_vk1a9h46rvjnqquxz02zyesh0ct29szh7vv9x7r2h87ttmnkgrfgguqhz0mtc
</pre>

Generating delegation verification key is the similar (the only difference is role=2)

```console
cardano-address key child 1854H/1815H/0H/2/0 < root_shared.xsk | cardano-address key public --without-chain-code > stake_shared.vk
```
<pre>
stake_shared_vk18a8z5dcrlwene88n84j6dm9yvj5rt296fjtresqnunmacetdcymquyq43z
</pre>

> :information_source: The last segment in the path is the key index, which can be incremented to derive more keys. Up `2^31-1` keys are possible.


### How to construct a multisig script hash (<strong>script.hash</strong>)

We consider `addr_shared.1.vk` and `addr_shared.2.vk` obtained like `addr_shared.vk` but by replacing the final index by `1` and `2` respectively.

```console
cardano-address key child 1854H/1815H/0H/0/1 < root_shared.xsk | cardano-address key public --without-chain-code > addr_shared.1.vk
```
<pre>
addr_shared_vk1wgj79fxw2vmxkp85g88nhwlflkxevd77t6wy0nsktn2f663wdcmqcd4fp3
</pre>

```console
cardano-address key child 1854H/1815H/0H/0/2 < root_shared.xsk | cardano-address key public --without-chain-code > addr_shared.2.vk
```
<pre>
addr_shared_vk1jthguyss2vffmszq63xsmxlpc9elxnvdyaqk7susl4sppp2s9xqsuszh44
</pre>

```console
cardano-address script hash "all [$(cat addr_shared.1.vk), $(cat addr_shared.2.vk)]" > script.hash
```
<pre>
script1gr69m385thgvkrtspk73zmkwk537wxyxuevs2u9cukglvtlkz4k

This script requires the signature from both signing keys corresponding to `shared_addr.1.vk` and `shared_addr.2.vk` (i.e., shared_addr.1.sk and shared_addr.2.sk) in order to be valid. Similarly, we could require only one of the two signatures:

We can also use extended verification, eiher payment or delegation, keys. They can be obtained as the non-extended ones by using `--with-chain-code` option rather than `--without-chain-option` as above. They will give rise to the same script hash as for verification keys chain code is stripped upon calculation.
</pre>

```console
cardano-address key child 1854H/1815H/0H/0/1 < root_shared.xsk | cardano-address key public --with-chain-code > addr_shared.1.xvk
```
<pre>
addr_shared_xvk1wgj79fxw2vmxkp85g88nhwlflkxevd77t6wy0nsktn2f663wdcmqhlfft3dn0qcn6q99dvlfl2ws5duy6w65zks5jgufe60fg839sysavl5pc
</pre>

```console
cardano-address key child 1854H/1815H/0H/0/2 < root_shared.xsk | cardano-address key public --with-chain-code > addr_shared.2.xvk
```
<pre>
addr_shared_xvk1jthguyss2vffmszq63xsmxlpc9elxnvdyaqk7susl4sppp2s9xq3zegcxtslhpghmadrlvsphssfjqp3mxg9gca27e35wpu43lqjqnsmjvxuw
</pre>

```console
cardano-address script hash "all [$(cat addr_shared.1.xvk), $(cat addr_shared.2.xvk)]"
```
<pre>
script1gr69m385thgvkrtspk73zmkwk537wxyxuevs2u9cukglvtlkz4k
</pre>

which is equivalent (functionally, but not in terms of hash value) to :

```console
cardano-address script hash "at_least 1 [$(cat addr_shared.1.xvk), $(cat addr_shared.2.xvk)]"
```
<pre>
script13uf3fz3ts5srpjc5zcfe977uvnyvp36wcvxuudryegz0zpjlx6a
</pre>

### How to construct a multisig script hash with timelocks

```console
 cardano-address script hash "all [$(cat addr_shared.1.xvk), $(cat addr_shared.2.xvk), active_from 100, active_until 120]"
```
<pre>
script1nugjzwfs2t9htl7s3dv9ajnd5us8pctpa8aj4ank8dnd6d6unul
</pre>


### How to validate a script

```console
 cardano-address script validate "at_least 1 [$(cat addr_shared.1.xvk), $(cat addr_shared.2.xvk), $(cat addr_shared.2.xvk)]"
```
<pre>
Validated.
</pre>

```console
 cardano-address script validate --recommended  "at_least 1 [$(cat addr_shared.1.xvk), $(cat addr_shared.2.xvk), $(cat addr_shared.2.xvk)]"
```
<pre>
Not validated: The list inside a script has duplicate keys (which is not recommended)..
</pre>

### How to get preimage for a script

```console
cardano-address script preimage "all [addr_shared_vkh1zxt0uvrza94h3hv4jpv0ttddgnwkvdgeyq8jf9w30mcs6y8w3nq, addr_shared_vkh1y3zl4nqgm96ankt96dsdhc86vd5geny0wr7hu8cpzdfcqskq2cp]"
```
<pre>
008201828200581c1196fe3062e96b78dd959058f5adad44dd663519200f2495d17ef10d8200581c2445facc08d975d9d965d360dbe0fa63688ccc8f70fd7e1f01135380
</pre>

```console
 cardano-address script preimage "all [addr_shared_vkh1zxt0uvrza94h3hv4jpv0ttddgnwkvdgeyq8jf9w30mcs6y8w3nq, active_from 100, active_until 150]"
```
<pre>
008201838200581c1196fe3062e96b78dd959058f5adad44dd663519200f2495d17ef10d8204186482051896
</pre>

### How to generate a payment script address from a script hash (<strong>script.addr</strong>)

```console
cardano-address address payment --network-tag testnet < script.hash > script.addr
```
<pre>
addr_test1wpq0ghwy73wapjcdwqxm6ytwe66j8eccsmn9jptshrjerashp7y82
</pre>

### How to generate a payment script address from a script (<strong>script.addr</strong>)

```console
cardano-address address payment --network-tag testnet "all [$(cat addr_shared.1.xvk), $(cat addr_shared.2.xvk)]"  > script.addr
```
<pre>
addr_test1wpq0ghwy73wapjcdwqxm6ytwe66j8eccsmn9jptshrjerashp7y82
</pre>

### How to generate a delegated payment address, i.e. base address, from a script hash (<strong>base.addr</strong>)

```console
cardano-address script hash "all [$(cat addr_shared.1.xvk), $(cat addr_shared.2.xvk), active_from 100, active_until 120]" > script.stake.hash
```
<pre>
script1nugjzwfs2t9htl7s3dv9ajnd5us8pctpa8aj4ank8dnd6d6unul
</pre>

```console
cardano-address address delegation $(cat script.stake.hash) < script.addr > base.addr
```
<pre>
addr_test1xpq0ghwy73wapjcdwqxm6ytwe66j8eccsmn9jptshrjera5lzysnjvzjed6ll5yttp0v5md8ypcwzc0flv40va3mvmwsl7grs3
</pre>

### How to generate a delegated payment address, i.e. base address, from a script (<strong>base.addr</strong>)

```console
cardano-address address delegation "all [$(cat addr_shared.1.xvk), $(cat addr_shared.2.xvk), active_from 100, active_until 120]" < script.addr > base.addr
```
<pre>
addr_test1xpq0ghwy73wapjcdwqxm6ytwe66j8eccsmn9jptshrjera5lzysnjvzjed6ll5yttp0v5md8ypcwzc0flv40va3mvmwsl7grs3
</pre>

### How to generate a stake address from a script hash (<strong>stake.addr</strong>)

```console
cardano-address address stake --network-tag testnet < script.stake.hash > stake.addr
```
<pre>
stake_test17z03zgfexpfvka0l6z94shk2dknjqu8pv85lk2hkwcakdhgx52yaj
</pre>

### How to generate a stake address from a script (<strong>stake.addr</strong>)

```console
cardano-address address stake --network-tag testnet "all [$(cat addr_shared.1.xvk), $(cat addr_shared.2.xvk), active_from 100, active_until 120]" > stake.addr
```
<pre>
stake_test17z03zgfexpfvka0l6z94shk2dknjqu8pv85lk2hkwcakdhgx52yaj
</pre>

### How to generate drep keys (<strong>drep</strong>)

```console
cat root.xsk
```
<pre>
root_xsk1hqzfzrgskgnpwskxxrv5khs7ess82ecy8za9l5ef7e0afd2849p3zryje8chk39nxtva0sww5me3pzkej4rvd5cae3q3v8eu7556n6pdrp4fdu8nsglynpmcppxxvfdyzdz5gfq3fefjepxhvqspmuyvmvqg8983
</pre>

```console
cardano-address key child 1852H/1815H/0H/3/0 < root.xsk > drep.xsk
```
<pre>
drep_xsk1vpdsm49smzmdwhd4kjmm2mdyljjysm746rafjr7r8kgfanj849psw8pfm305g59wng0akw3qzppmfh6k5z7gx66h2vppu022m4eqaj26rh6d7en9tf9fu52hmysjzuacaxfmfya65h8jmddrclwf3kxl8snfs3eg
</pre>

```console
cardano-address key public --with-chain-code < drep.xsk > drep.xvk
```
<pre>
drep_xvk1mg7xae48d7z4nntd35tey0jmclxaavwmk3kw2lkkt07p3s3x3yy45805manx2kj2neg40kfpy9em36vnkjfm4fw09k66837unrvd70qq8ewzf
</pre>

```console
cardano-address key public --without-chain-code < drep.xsk > drep.vk
```
<pre>
drep_vk1mg7xae48d7z4nntd35tey0jmclxaavwmk3kw2lkkt07p3s3x3yysra6588
</pre>

```console
cardano-address key hash --cip-0105 < drep.xvk > drep.vkh
```
<pre>
drep_vkh1sp5xhvmj0asztqfsjyta3cwvq7jppc2rwmfcsggp62va5hqgpg4
</pre>

```console
cat drep.vkh | bech32
```
<pre>
80686bb3727f602581309117d8e1cc07a410e14376d3882101d299da
</pre>

```console
cat drep.vkh | bech32 drep > drep.deprecated
```
<pre>
drep1sp5xhvmj0asztqfsjyta3cwvq7jppc2rwmfcsggp62va538nup0
</pre>

```console
cat drep.deprecated | bech32
```
<pre>
80686bb3727f602581309117d8e1cc07a410e14376d3882101d299da
</pre>

```console
cardano-address key hash < drep.xvk > drep.credential
```
<pre>
drep1y2qxs6anwflkqfvpxzg30k8pesr6gy8pgdmd8zppq8ffnksapjznm
</pre>

```console
cat drep.credential | bech32
```
<pre>
2280686bb3727f602581309117d8e1cc07a410e14376d3882101d299da

(there is the expected 0x22 prepended byte as it is drep key hash credential in accordance to CIP-0129. The corresponding key hash credential is '80686bb3727f602581309117d8e1cc07a410e14376d3882101d299da' and it is the same as in case of both `drep.vkh` and `drep.deprecated`).
</pre>

### How to create script and its hash from drep keys (<strong>drep</strong>)


```console
cat drep.vkh
```
<pre>
drep_vkh1sp5xhvmj0asztqfsjyta3cwvq7jppc2rwmfcsggp62va5hqgpg4
</pre>

```console
cat drep.deprecated
```
<pre>
drep1sp5xhvmj0asztqfsjyta3cwvq7jppc2rwmfcsggp62va538nup0
</pre>

```console
cat drep.credential
```
<pre>
drep1y2qxs6anwflkqfvpxzg30k8pesr6gy8pgdmd8zppq8ffnksapjznm
</pre>

```console
cardano-address script hash "all [$(cat drep.xvk), active_from 100, active_until 120]"
```
<pre>
drep_script1eeccqnkak63vtp32l3epv5hcn8qpc2nxz4drxzadvj9q78ysk3q
</pre>

```console
cardano-address script hash "all [$(cat drep.deprecated), active_from 100, active_until 120]"
```
<pre>
drep_script1eeccqnkak63vtp32l3epv5hcn8qpc2nxz4drxzadvj9q78ysk3q
</pre>

```console
cardano-address script hash "all [$(cat drep.credential), active_from 100, active_until 120]"
```
<pre>
drep_script1eeccqnkak63vtp32l3epv5hcn8qpc2nxz4drxzadvj9q78ysk3q
</pre>

```console
cardano-address script hash "all [$(cat drep.credential), active_from 100, active_until 120]" | bech32
```
<pre>
ce71804eddb6a2c5862afc721652f899c01c2a66155a330bad648a0f
</pre>

```console
cardano-address script hash --with-byte "all [$(cat drep.credential), active_from 100, active_until 120]"
```
<pre>
drep1y088rqzwmkm293vx9t78y9jjlzvuq8p2vc245vct44jg5rcyp8s2d
</pre>

```console
cardano-address script hash --with-byte "all [$(cat drep.credential), active_from 100, active_until 120]" | bech32
```
<pre>
23ce71804eddb6a2c5862afc721652f899c01c2a66155a330bad648a0f

(there is the expected 0x23 prepended byte as it is drep script hash credential in accordance to CIP-0129. The corresponding script hash credential is 'ce71804eddb6a2c5862afc721652f899c01c2a66155a330bad648a0f' and it is the same irrespective of how the script hash is constructed, i.e.,  from `drep.vkh`, `drep.credential` or `drep.deprecated`).
</pre>


### How to generate cold committee keys (<strong>cc_cold</strong>)

```console
cat root.xsk
```
<pre>
root_xsk1hqzfzrgskgnpwskxxrv5khs7ess82ecy8za9l5ef7e0afd2849p3zryje8chk39nxtva0sww5me3pzkej4rvd5cae3q3v8eu7556n6pdrp4fdu8nsglynpmcppxxvfdyzdz5gfq3fefjepxhvqspmuyvmvqg8983
</pre>

```console
cardano-address key child 1852H/1815H/0H/4/0 < root.xsk > cold.xsk
```
<pre>
cc_cold_xsk1fp4megtpn4vu4cug2lmsyhg4xvnnar55q6k8wp5e6f2h8jz849ph8v8jhm0qffw8v6ut7x8wqvr07m9ccaspezrkexcafu284w6gpqexspqujj8glw0d70rwuemk0924zjhscgcfnevy29zr0fc57tvjmg7jvvqh
</pre>

```console
cardano-address key public --with-chain-code < cold.xsk > cold.xvk
```
<pre>
cc_cold_xvk1dg8d5du0v4ukqkfgset50xncudhwlfzz2p6epv096x0ndl8jsgzzdqzpe9yw37u7mu7xaenhv7242990ps3sn8jcg52yx7n3fuke9kst5t2py
</pre>

```console
cardano-address key public --without-chain-code < cold.xsk > cold.vk
```
<pre>
cc_cold_vk1dg8d5du0v4ukqkfgset50xncudhwlfzz2p6epv096x0ndl8jsgzqmwj2x5
</pre>

```console
cardano-address key hash --cip-0105 < cold.xvk > cold.vkh
```
<pre>
cc_cold_vkh1d7yw362prvnae5fc8063xdeapws9ptzdgjkqd4dk3qddctn5rch
</pre>

```console
cat cold.vkh  | bech32
```
<pre>
6f88e8e9411b27dcd1383bf513373d0ba050ac4d44ac06d5b6881adc
</pre>

```console
cat cold.vkh  | bech32 cc_cold > cold.deprecated
```
<pre>
cc_cold1d7yw362prvnae5fc8063xdeapws9ptzdgjkqd4dk3qddccyzfjm
</pre>

```console
cat cold.deprecated | bech32
```
<pre>
6f88e8e9411b27dcd1383bf513373d0ba050ac4d44ac06d5b6881adc
</pre>

```console
cardano-address key hash < cold.xvk > cold.credential
```
<pre>
cc_cold1zfhc368fgydj0hx38qal2yeh8596q59vf4z2cpk4k6yp4hqy3mpsx
</pre>

```console
cat cold.credential | bech32
```
<pre>
126f88e8e9411b27dcd1383bf513373d0ba050ac4d44ac06d5b6881adc

(there is the expected 0x12 prepended byte as it is cc cold key hash credential in accordance to CIP-0129. The corresponding key hash is '6f88e8e9411b27dcd1383bf513373d0ba050ac4d44ac06d5b6881adc' and it is the same as in case of both `cold.vkh` and `cold.deprecated`).
</pre>

### How to create script and its hash from cold committee keys (<strong>drep</strong>)

```console
cat cold.vkh
```
<pre>
cc_cold_vkh1d7yw362prvnae5fc8063xdeapws9ptzdgjkqd4dk3qddctn5rch
</pre>

```console
cat cold.deprecated
```
<pre>
cc_cold1d7yw362prvnae5fc8063xdeapws9ptzdgjkqd4dk3qddccyzfjm
</pre>

```console
cat cold.credential
```
<pre>
cc_cold1zfhc368fgydj0hx38qal2yeh8596q59vf4z2cpk4k6yp4hqy3mpsx
</pre>

```console
cardano-address script hash "all [$(cat cold.xvk), active_from 100, active_until 120]"
```
<pre>
cc_cold_script18zy6g0vu7ajzmzamkvysfzc0nnfpf8w3n7404xxhaz2jqexhzw5
</pre>

```console
cardano-address script hash "all [$(cat cold.deprecated), active_from 100, active_until 120]"
```
<pre>
cc_cold_script18zy6g0vu7ajzmzamkvysfzc0nnfpf8w3n7404xxhaz2jqexhzw5
</pre>

```console
cardano-address script hash "all [$(cat cold.credential), active_from 100, active_until 120]"
```
<pre>
cc_cold_script18zy6g0vu7ajzmzamkvysfzc0nnfpf8w3n7404xxhaz2jqexhzw5
</pre>

```console
cardano-address script hash "all [$(cat cold.credential), active_from 100, active_until 120]" | bech32
```
<pre>
3889a43d9cf7642d8bbbb309048b0f9cd2149dd19faafa98d7e89520
</pre>

```console
cardano-address script hash --with-byte "all [$(cat cold.credential), active_from 100, active_until 120]"
```
<pre>
cc_cold1zvugnfpannmkgtvthwesjpytp7wdy9ya6x06475c6l5f2gqcxtssu
</pre>

```console
cardano-address script hash --with-byte "all [$(cat cold.credential), active_from 100, active_until 120]" | bech32
```
<pre>
133889a43d9cf7642d8bbbb309048b0f9cd2149dd19faafa98d7e89520

(there is the expected 0x13 prepended byte as it is cc cold script hash credential in accordance to CIP-0129. The corresponding script hash credential is '3889a43d9cf7642d8bbbb309048b0f9cd2149dd19faafa98d7e89520' and it is the same irrespective of how the script hash is constructed, i.e.,  from `cold.vkh`, `cold.credential` or `cold.deprecated`).
</pre>

### How to generate hot committee keys (<strong>cc_hot</strong>)

```console
cat root.xsk
```
<pre>
root_xsk1hqzfzrgskgnpwskxxrv5khs7ess82ecy8za9l5ef7e0afd2849p3zryje8chk39nxtva0sww5me3pzkej4rvd5cae3q3v8eu7556n6pdrp4fdu8nsglynpmcppxxvfdyzdz5gfq3fefjepxhvqspmuyvmvqg8983
</pre>

```console
cardano-address key child 1852H/1815H/0H/5/0 < root.xsk > hot.xsk
```
<pre>
cc_hot_xsk14z9ktfggpsm8sqd5ecepv9f4estxkukfualezuxrfry0mjj849puxsq7ch3tw67d7rfr4smvaa2u3tkfu675mxw85zlpafp6llfex7re88wh22s8f83ehn6uejgfrm74x8y98xlwdmgy64ufctwernp64umnr5uk
</pre>

```console
cardano-address key public --with-chain-code < hot.xsk > hot.xvk
```
<pre>
cc_hot_xvk1a5q4r34xzm0r6y728d4gmrl7jvrfuh7r022k7wh5mzwmyg7d7l3hjwwaw54qwj0rn084enysj8ha2vwg2wd7umksf4tcnskaj8xr4tcempwly
</pre>

```console
cardano-address key public --without-chain-code < hot.xsk > hot.vk
```
<pre>
cc_hot_vk1a5q4r34xzm0r6y728d4gmrl7jvrfuh7r022k7wh5mzwmyg7d7l3s3fzqkv
</pre>

```console
cardano-address key hash --cip-0105 < hot.xvk > hot.vkh
```
<pre>
cc_hot_vkh1xk94yxqufrm5sjfv535hlnky8cf9fzg5kvp3r4qz9d5ezk2qmuz
</pre>

```console
cat hot.vkh | bech32
```
<pre>
358b52181c48f748492ca4697fcec43e12548914b30311d4022b6991
</pre>

```console
cat hot.vkh  | bech32 cc_hot > hot.deprecated
```
<pre>
cc_hot1xk94yxqufrm5sjfv535hlnky8cf9fzg5kvp3r4qz9d5ezua5p8v
</pre>

```console
cat hot.deprecated | bech32
```
<pre>
358b52181c48f748492ca4697fcec43e12548914b30311d4022b6991
</pre>

```console
cardano-address key hash < hot.xvk > hot.credential
```
<pre>
cc_hot1qg6ck5scr3y0wjzf9jjxjl7wcslpy4yfzjesxyw5qg4knyg9ckh0d
</pre>

```console
cat hot.credential | bech32
```
<pre>
02358b52181c48f748492ca4697fcec43e12548914b30311d4022b6991

(there is the expected 0x02 prepended byte as it is cc cold key hash credential in accordance to CIP-0129. The corresponding key hash credential is '358b52181c48f748492ca4697fcec43e12548914b30311d4022b6991' and it is the same as in case of both `hot.vkh` and `hot.deprecated`).
</pre>

### How to create script and its hash from hot committee keys (<strong>drep</strong>)


```console
cat hot.vkh
```
<pre>
cc_hot_vkh1xk94yxqufrm5sjfv535hlnky8cf9fzg5kvp3r4qz9d5ezk2qmuz
</pre>

```console
cat hot.deprecated
```
<pre>
cc_hot1xk94yxqufrm5sjfv535hlnky8cf9fzg5kvp3r4qz9d5ezua5p8v
</pre>

```console
cat hot.credential
```
<pre>
cc_hot1qg6ck5scr3y0wjzf9jjxjl7wcslpy4yfzjesxyw5qg4knyg9ckh0d
</pre>

```console
cardano-address script hash "all [$(cat hot.xvk), active_from 100, active_until 120]"
```
<pre>
cc_hot_script14xptkz0f6kv85nctxuycj0vm73u7ajuz4rglxn5qgzncsdq80mv
</pre>

```console
cardano-address script hash "all [$(cat hot.deprecated), active_from 100, active_until 120]"
```
<pre>
cc_hot_script14xptkz0f6kv85nctxuycj0vm73u7ajuz4rglxn5qgzncsdq80mv
</pre>

```console
cardano-address script hash "all [$(cat hot.credential), active_from 100, active_until 120]"
```
<pre>
cc_hot_script14xptkz0f6kv85nctxuycj0vm73u7ajuz4rglxn5qgzncsdq80mv
</pre>

```console
cardano-address script hash "all [$(cat hot.credential), active_from 100, active_until 120]" | bech32
```
<pre>
a982bb09e9d5987a4f0b3709893d9bf479eecb82a8d1f34e8040a788
</pre>

```console
cardano-address script hash --with-byte "all [$(cat hot.credential), active_from 100, active_until 120]"
```
<pre>
cc_hot1qw5c9wcfa82es7j0pvmsnzfan068nmkts25dru6wspq20zqsumm4q
</pre>

```console
cardano-address script hash --with-byte "all [$(cat hot.credential), active_from 100, active_until 120]" | bech32
```
<pre>
03a982bb09e9d5987a4f0b3709893d9bf479eecb82a8d1f34e8040a788

(there is the expected 0x03 prepended byte as it is cc hot script hash credential in accordance to CIP-0129. The corresponding script hash credential is 'a982bb09e9d5987a4f0b3709893d9bf479eecb82a8d1f34e8040a788' and it is the same irrespective of how the script hash is constructed, i.e.,  from `hot.vkh`, `hot.credential` or `hot.deprecated`).
</pre>


### How to get signing key and chain code from an extended signing key (<strong>drep.sk</strong>)

```console
cat drep.xsk
```
<pre>
drep_xsk1vpdsm49smzmdwhd4kjmm2mdyljjysm746rafjr7r8kgfanj849psw8pfm305g59wng0akw3qzppmfh6k5z7gx66h2vppu022m4eqaj26rh6d7en9tf9fu52hmysjzuacaxfmfya65h8jmddrclwf3kxl8snfs3eg
</pre>

```console
cardano-address key private --signing-key < drep.xsk
```
<pre>
drep_sk1vpdsm49smzmdwhd4kjmm2mdyljjysm746rafjr7r8kgfanj849psw8pfm305g59wng0akw3qzppmfh6k5z7gx66h2vppu022m4eqajg5xmwma
</pre>

```console
cardano-address key private --signing-key < drep.xsk | bech32
```
<pre>
605b0dd4b0d8b6d75db5b4b7b56da4fca4486fd5d0fa990fc33d909ece47a943071c29dc5f4450ae9a1fdb3a201043b4df56a0bc836b5753021e3d4add720ec9
</pre>

```console
cardano-address key private --chain-code < drep.xsk
```
<pre>
5a1df4df66655a4a9e5157d9212173b8e993b493baa5cf2db5a3c7dc98d8df3c
</pre>

```console
echo drep_xsk1vpdsm49smzmdwhd4kjmm2mdyljjysm746rafjr7r8kgfanj849psw8pfm305g59wng0akw3qzppmfh6k5z7gx66h2vppu022m4eqaj26rh6d7en9tf9fu52hmysjzuacaxfmfya65h8jmddrclwf3kxl8snfs3eg | cardano-address key inspect
```
<pre>
\{
    "chain_code": "5a1df4df66655a4a9e5157d9212173b8e993b493baa5cf2db5a3c7dc98d8df3c",
    "extended_key": "605b0dd4b0d8b6d75db5b4b7b56da4fca4486fd5d0fa990fc33d909ece47a943071c29dc5f4450ae9a1fdb3a201043b4df56a0bc836b5753021e3d4add720ec9",
    "key_type": "private"
\}
</pre>

`key inspect` also accepts base16 and base58 encoded input, non-extended keys
(`*_vk` and `*_sk`), key hashes (`*_vkh`, `drep_vkh`, `cc_cold_vkh`,
`cc_hot_vkh`) and governance credentials (`drep`, `cc_cold`, `cc_hot`, plus
their CIP-0129 hex form). Key hashes are reported with their `role` and, for
governance roles, both the CIP-0129 `credential` and the legacy CIP-0105
`legacy_credential`:

```console
echo drep_vkh19j5we8gp7rwk76thsev54ns2mkx5wfhavgx405ypga08x6qj5gn | cardano-address key inspect
```
<pre>
\{
    "credential": "drep1ygk23myaq8cd6mmfw7r9jjkwptwc63exl43q647ss9r4uucr5yq0s",
    "hash": "2ca8ec9d01f0dd6f697786594ace0add8d4726fd620d57d081475e73",
    "key_type": "hash",
    "legacy_credential": "drep_vkh19j5we8gp7rwk76thsev54ns2mkx5wfhavgx405ypga08x6qj5gn",
    "role": "representative"
\}
</pre>


### How to generate script validation, preimage and script hash from script composed of drep (<strong>drep_script</strong>)

```console
cat drep
```
<pre>
drep1sp5xhvmj0asztqfsjyta3cwvq7jppc2rwmfcsggp62va538nup0
</pre>

```console
cardano-address script validate "all [$(cat drep),active_from 5001]"
```
<pre>
Validated.
</pre>

```console
cardano-address script validate "all [$(cat drep),$(cat hot)]"
```
<pre>
Not validated: All keys of a script must have the same role: payment, delegation, policy, representative, committee cold or committee hot.
</pre>

```console
cardano-address script preimage "all [$(cat drep),active_from 5001]"
```
<pre>
008201828200581c80686bb3727f602581309117d8e1cc07a410e14376d3882101d299da8204191389
</pre>

```console
cardano-address script hash "all [$(cat drep),active_from 5001]"
```
<pre>
drep_script1608hfeauc3hvfpvdcqwfdhyd2cfm6j42rp62ckqrskazy57w2zt
</pre>

The script hash (or a governance script credential) can be inspected with
`script inspect`, which accepts bech32, base16 or base58 input:

```console
echo drep_script1608hfeauc3hvfpvdcqwfdhyd2cfm6j42rp62ckqrskazy57w2zt | cardano-address script inspect
```
<pre>
\{
    "credential": "drep1y0fu7a88hnzxa3y93hqpe9ku34tp80224gv8ftzcqwzm5gsp5y9q7",
    "legacy_credential": "drep_script1608hfeauc3hvfpvdcqwfdhyd2cfm6j42rp62ckqrskazy57w2zt",
    "role": "representative",
    "script_hash": "d3cf74e7bcc46ec4858dc01c96dc8d5613bd4aaa1874ac580385ba22"
\}
</pre>

### Correspondence between keys in cardano-addresses and cardano-cli (<strong>key.xsk key.xvk key.vk key.hash</strong>)

Let's assume we have mnemonic
```console
cat recovery-phrase.prv
```
<pre>
nothing heart matrix fly sleep slogan tomato pulse what roof rail since plastic false enlist
</pre>

Construct root extended private key
```console
cardano-address key from-recovery-phrase Shelley < recovery-phrase.prv > root.xprv
```
<pre>
root_xsk1apjwjs3ksgm5mnnk0cc5v5emgv0hmafmmy8tffay5s2ffk69830whwznr46672ruucdzwwtv9upv72e4ylrypyz5m6cyh0p00t7n3u3agt20lv32j4kxcqlkzu78nzjx0ysxxlc2ghfz9prxfmrds802xsuhh404~
</pre>

Construct extended private key for account ix=0H, role=0 and address ix=0
```console
cardano-address key child 1852H/1815H/0H/0/0 < root.xprv > key.xsk
```
<pre>
addr_xsk1kzl5vgev0u843tfnxqcwg0lmaf7zhdhczddaqhas6dp6m6z98302e3avp8mhu94kxkpj2gss064f74km3rrptafh4fsztekz8k5c469shcvx35wrdmus3xemp984lcwhs0jdtl4pfcsrfspe00h9pej6rg8drvcv
</pre>

Create extended signing key using cardano-cli
```console
cardano-cli key convert-cardano-address-key --shelley-payment-key --signing-key-file key.xsk --out-file key.skey
```
<pre>
\{
    "type": "PaymentExtendedSigningKeyShelley_ed25519_bip32",
    "description": "",
    "cborHex": "5880b0bf46232c7f0f58ad333030e43ffbea7c2bb6f8135bd05fb0d343ade8453c5eacc7ac09f77e16b635832522107eaa9f56db88c615f537aa6025e6c23da98ae8fbbbf6410e24532f35e9279febb085d2cc05b3b2ada1df77ea1951eb694f3834b0be1868d1c36ef9089b3b094f5fe1d783e4d5fea14e2034c0397bee50e65a1a"
\}

The cborhex here contains of 4 parts:
1. prefix 5880 - bytestring of 128 bytes
2. signing key (64 bytes) - b0bf46232c7f0f58ad333030e43ffbea7c2bb6f8135bd05fb0d343ade8453c5eacc7ac09f77e16b635832522107eaa9f56db88c615f537aa6025e6c23da98ae8
3. verification key (32 bytes) - fbbbf6410e24532f35e9279febb085d2cc05b3b2ada1df77ea1951eb694f3834
4. chain code (32 bytes) - b0be1868d1c36ef9089b3b094f5fe1d783e4d5fea14e2034c0397bee50e65a1a
</pre>

Create corresponding verification key using cardano-cli
```console
cardano-cli key verification-key --signing-key-file key.skey --verification-key-file key.vkey
```
<pre>
\{
    "type": "PaymentExtendedVerificationKeyShelley_ed25519_bip32",
    "description": "",
    "cborHex": "5840fbbbf6410e24532f35e9279febb085d2cc05b3b2ada1df77ea1951eb694f3834b0be1868d1c36ef9089b3b094f5fe1d783e4d5fea14e2034c0397bee50e65a1a"
\}
The cborhex here contains of 3 parts:
1. prefix 5840 - bytestring of 64 bytes
2. verification key (32 bytes) - fbbbf6410e24532f35e9279febb085d2cc05b3b2ada1df77ea1951eb694f3834
3. chain code (32 bytes) - b0be1868d1c36ef9089b3b094f5fe1d783e4d5fea14e2034c0397bee50e65a1a
</pre>

Rule for prefixes:
  - CBOR-encoded bytestring (which is what the 58 identifies)
  - size (80 means 128 bytes, whereas 40 means 64 bytes, 20 means 32 bytes)

Create verification key hash using cardano-cli
```console
cardano-cli address key-hash --payment-verification-key-file key.vkey > key.hash
```
<pre>
0185545935760c5e370d01e6f4fedbb89b7fd79e115f2837cfab9ea8
</pre>

Alternatively, we can create non-extended key
```console
cardano-address key public --without-chain-code < key.xsk > key.vk
```
<pre>
addr_vk1lwalvsgwy3fj7d0fy707hvy96txqtvaj4ksa7al2r9g7k6208q6qmrv9k3
</pre>

Also, take notice that signing key can be translated to cborhex:
```console
cat key.xsk | bech32
```
<pre>
b0bf46232c7f0f58ad333030e43ffbea7c2bb6f8135bd05fb0d343ade8453c5eacc7ac09f77e16b635832522107eaa9f56db88c615f537aa6025e6c23da98ae8b0be1868d1c36ef9089b3b094f5fe1d783e4d5fea14e2034c0397bee50e65a1a
(signing key and chain code appended)
</pre>

Moreover, basing on key.vk one can get hash
```console
cardano-cli address key-hash --payment-verification-key $(cat key.vk) > key1.hash
```
<pre>
0185545935760c5e370d01e6f4fedbb89b7fd79e115f2837cfab9ea8
</pre>

Within cardano-addresses one can get cborhex of verification key (with chain code)
```console
cardano-address key public --with-chain-code < key.xsk | bech32
```
<pre>
fbbbf6410e24532f35e9279febb085d2cc05b3b2ada1df77ea1951eb694f3834b0be1868d1c36ef9089b3b094f5fe1d783e4d5fea14e2034c0397bee50e65a1a
(verification key and chain code appended)
</pre>

Within cardano-addresses one can get cborhex of verification key (without chain code)
```console
cardano-address key public --without-chain-code < key.xsk | bech32
```
<pre>
fbbbf6410e24532f35e9279febb085d2cc05b3b2ada1df77ea1951eb694f3834
(verification key without chain code)
</pre>

Then, we can get compute hash (but here we need to use without chain code):
```console
cardano-address key public --without-chain-code < key.xsk | cardano-address key hash | bech32
```
<pre>
0185545935760c5e370d01e6f4fedbb89b7fd79e115f2837cfab9ea8
</pre>

### Input encodings

Most commands that read data from stdin accept it in **bech32** (the format
produced by `cardano-address`), **base16** and — whenever the expected length
is unambiguous — **base58**. Input is detected in the order base16, base58,
bech32, and bech32 remains the recommended format.

The following commands accept bech32, base16 and base58 input:

- `key hash`
- `address payment`
- `address stake`
- `address bootstrap`
- `key inspect`
- `script inspect`

For `key hash`, `address payment`, `address stake` and `address bootstrap`, a
raw (base16 or base58) value is interpreted according to its length:

- **64 bytes** — an extended verification key, i.e. a 32-byte public key and
  its 32-byte chain code;
- **32 bytes** — a non-extended verification key;
- **28 bytes** — rejected for `key hash`, `address payment` and `address stake`
  as ambiguous: a raw credential of 28 bytes may equally be a key hash or a
  script hash, please provide the bech32-encoded form.

Raw input for `key hash` loses the role information carried by the bech32
human-readable prefix (e.g. `addr_xvk` vs `drep_xvk`), so the resulting hash
is printed as raw base16 with no bech32 prefix. `address bootstrap` requires a
64-byte extended public key.

The following commands deliberately keep **bech32-only** input:

- `key public`, `key private`, `key child`, `key walletid` — the
  human-readable prefix carries the role (and, for private keys, the key type)
  needed to select the output form;
- `address delegation`, `address pointer` — for backwards compatibility with
  existing behaviour, malformed input keeps reporting `Bech32 error:`.
- `address discover` — the bech32 prefix (`acct_xvk`, `acct_xsk` or `root_xsk`)
  is required to know which key role was supplied and whether to derive the
  default account.

`script hash`, `script preimage` and `script validate` take the script as a
command-line argument, or read it from stdin when the argument is omitted:

```console
cardano-address script hash < script.txt
```

When a script is supplied as an argument, the command does not read stdin at
all.

For example, the following are equivalent:

```console
cardano-address script hash "all [addr_shared_vkh1zxt0uvrza94h3hv4jpv0ttddgnwkvdgeyq8jf9w30mcs6y8w3nq]"
echo "all [addr_shared_vkh1zxt0uvrza94h3hv4jpv0ttddgnwkvdgeyq8jf9w30mcs6y8w3nq]" | cardano-address script hash
```

Both `script hash` and `script validate` exit with a non-zero status when the
script cannot be processed: `script validate` reports `Not validated: ...` on
stderr when the script fails validation, and `script hash` reports a
`NotUniformKeyType` error on stderr when the keys in the script do not have
the same role.
