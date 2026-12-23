# A tour of Spool

Each program is a page long and runs from the root of the repository.

| | |
|---|---|
| [`fibers.clj`](fibers.clj) | A hundred thousand tasks that wait at the same time |
| [`scopes.clj`](scopes.clj) | Tasks that end with the block that started them, whatever happens |
| [`c.clj`](c.clj) | SQLite from Clojure in a few declarations |
| [`server.clj`](server.clj) | A web server and its thousand visitors in one program |

```sh
bin/spool examples/tour/fibers.clj
bin/spool profile --flame profile.html examples/tour/server.clj
bin/spool build examples/tour/c.clj -o planets
```
