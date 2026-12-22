# Add-on libraries

Depend on one with a local or git coordinate, for example
`{spool/time {:local/root "../spool/libs/time"}}`. Run the tests of a
library from its directory with `../../bin/spool -M:test`.

| Library | Provides | Derived from |
|---|---|---|
| `time` | java.time formatting, time zones and locales | [jolt-lang/time](https://github.com/jolt-lang/time) at `635b9a2d71bb` |
| `yaml` | YAML through libyaml | [jolt-lang/yaml](https://github.com/jolt-lang/yaml) at `d166b39c9d08` |
| `router` | the reitit.Trie class for reitit | [jolt-lang/router](https://github.com/jolt-lang/router) at `56187c22b4ab` |
| `crypto` | JDK cryptography classes through OpenSSL | [jolt-lang/crypto](https://github.com/jolt-lang/crypto) at `b34b9537c37b` |

`tools/from-jolt` gave the sources the names of Spool. Each directory has the
license of the original and its notice, if there is one.
