# Native compiler bootstrap

`spool.ir` is portable Clojure data derived from the checkout of Jolt at
`6a659de` (upstream `6e73381`). It contains the prelude, macros, analyzer,
IR definitions, operation registry, and optimization passes in dependency
order, with the names of Spool. It excludes Jolt's Scheme code generator. The derived data is covered
by the original [license](LICENSE) and [notices](NOTICE).

The ordinary build takes this seed as input and needs only Coil and its
native backend. To repeat the original import using an existing Jolt
compiler and Chez, set `JOLT_ROOT` to that checkout and run `make seed`.
The bootstrap tool also writes the uncompressed, readable form of each
top-level IR node to `build/seed.edn` for inspection.

The wire format starts with CCIR1. Each entry has a marker byte 1,
namespace, source file, and a typed IR value. A zero marker ends the stream.
Text is a one-based string reference or zero followed by the length and
UTF-8 bytes of a new entry. Unsigned fields use LEB128. Tags and signed
integer encoding are shared by tools/export.ss and src/compiler/wire.coil.
