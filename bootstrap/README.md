# Compiler bootstrap

`spool.ir` is Spool's own `clojure.core`, base libraries and compiler as
analyzed, portable data. The sources are in [core](../core) and
[stdlib](../stdlib). An ordinary build takes this seed as input and needs only
Coil and its native backend.

After changing a file in `core/`, or one of the libraries listed in
`tools/seed.clj`, run

```sh
make seed
```

Spool then analyzes its own sources and writes a new seed. It does so until the
seed reproduces itself byte for byte, which takes a few seconds. Commit
`spool.ir` with the change. No other Clojure implementation takes part.

`spool.ir` and `host.ir`, which describes the host classes, were first derived
from Jolt at `6a659de` (upstream `6e73381`). The derived data is covered by the
original [license](LICENSE) and [notices](NOTICE).

The wire format starts with CCIR1. Each entry has a marker byte 1,
namespace, source file, and a typed IR value. A zero marker ends the stream.
Text is a one-based string reference or zero followed by the length and
UTF-8 bytes of a new entry. Unsigned fields use LEB128. `tools/seed.clj` writes
it and `src/compiler/wire.coil` reads it.
