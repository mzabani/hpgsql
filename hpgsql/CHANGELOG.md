## v0.6.0

- Fixes a bug where different prepared statements with the exact same query text but differently typed query arguments resolved to the same prepared statement.
- Made `resetConnectionState`'s semantics a bit different: it waits for existing queries to finish like most other functions, and is also now interruption-safe.
- Some TODOs in the codebase relating to extreme edge-cases of interruption safety of `withTransaction` have been squashed, with a stress test for interruption safety added.

## v0.5.0

### Breaking changes warning

- hpgsql now supports newer versions of the `crypton` package. For that, there is a new `ram` cabal flag that defaults to True (`ram` is a successor of the `memory` package). Users of _stack_ might need to set `ram: false` depending on the age of their package set. Thank you @mikatammi for the contribution.
- `rawBytesFieldDecoder` has been changed to allow failure without using `error` in PG enum decoders. It should be really easy to adapt to this change, and I expect this to be an uncommonly used method.

### Other changes
- New methods to decode an unknown-at-compile-time number of fields for queries.
- Support PG 19 explicitly by testing it in our CI pipeline. PG 14 testing is now dropped.
- Tightening up of internals, mostly making fewer states representable.

## v0.4.0

This is a performance improvement and bugfixing release, with very few features added. Users are highly encouraged to upgrade.

- `vALUES` was encoding the list in reverse order, and that has been fixed. Shouldn't have affected order-insensitive queries, but is embarrassing.
- Fix a connection hanging if postgres killed the connection abruptly, when either sending or receiving to/from the socket. Now a proper exception is thrown.
- Fix a parameter interpolation bug that caused an infinite loop at run time, before queries were even sent to postgres.
- Fix COPY deadlocking when trying to run syntactically invalid COPY statements.
- Fix wrong scale when encoding `numeric` values as per the postgres `scale(numeric)` function.
- Fix stale `transactionStatus` immediately after `putCopyError`.
- Add missing client nonce check in ScramSHA256 authentication.
- Throw informative exception instead of deadlocking os cross-query contamination when attempting to use documented-to-be-undefined-behaviour code patterns, that is: attempting to resume a Stream from a previous query _while_ another query is running will now throw an exception.
- Some (likely rare) cases of the SQL quasi quoter not throwing a good type error or RecordWildCards producing partial objects when uside inside `#{}` fixed.
- Support non-ASCII characters in roles' passwords.
- Added a `Monoid Query` instance.
- Domain types in both arrays and custom types can now be decoded, and `DomainType` now has more information in it.
- In terms of raw row decoding performance, we now beat Npgsql and are close to tokio-postgres in one benchmark. Read more below.

No breaking API changes in non-Internal modules in this version, but we now recommend using `fieldRowDecoder` instead of `singleField fieldDecoder` where you can. They're equivalent when compiling with -O1 due to rewrite rules, but the former is more performant when compiling with no optimizations.

## v0.3.0
- Support GHC 9.12
- Support OverloadedRecordDot inside the `sql` quasiquoter
- Fix the lack of type-checking query fields when using RowDecoderMonadic
- Also when using RowDecoderMonadic, a previously cryptic error message has been improved
- Performance materializing query results improved by ~23% in some benchmarks
- Binary COPY made ~4.3% faster
- Users can supply non-default connection options, including the minimum socket recv size
- Dropped dependencies cereal and transformers
- Replaced dependency haskell-src-meta with ghc-lib-parser

To support OverloadedRecordDot in the `sql` quasiquoter, we have a brand new implementation of a Haskell expression parser instead of using haskell-src-meta's. Parts of the Haskell language might no longer be supported as parameters in the quasiquoter, but the more commonly used ones should be there, and error messages should be helpful to guide you in case you run into an unsupported case.

Thank you Brandon Chinn and Nick Ivanych for your contributions.

## v0.2.0.1

- Major fix: connecting via TCP on MacOS could fail completely. Thanks @luntain for the contribution.
- Performance materializing query results improved by ~17%
- Future-proofing for a future protocol change: accepting longer backend secret keys.

## v0.2.0.0

- Fixed a bug where an asynchronous exception thrown at the right time could hide an `IrrecoverableHpgsqlError` when using `withTransaction`. Thank you Yuras for the report.
- SCRAM-SHA-256 authentication implemented.
- Added `connectionIsClosed` function.
- `resetConnectionState` made much more thorough, to the image of the `DISCARD ALL` statement.
- `pipelineMay` and `pipelineMayWith` publicly exported.
