# Spool

Spool is a native implementation of Clojure, written in
[Coil](https://github.com/jimmyhmiller/coil). It needs no JVM. It currently
runs on Apple Silicon macOS.

```sh
make
bin/spool -e '(println (reduce + (range 10)))'
bin/spool -m my.app
bin/spool build --no-jit -m my.app -o my-app
```

- [Write Coil for Clojure](HOST.md)
- [Run Java classes](JVM.md)
- [Benchmarks, memory and application size](BENCHMARKS.md)
- [Add-on libraries](libs/README.md)

## License

Spool is derived from [Jolt](https://github.com/jolt-lang/jolt) by Dmitri
Sotnikov and contributors. Both are under the Eclipse Public License 2.0. See
[LICENSE](LICENSE) and [NOTICE](NOTICE).
