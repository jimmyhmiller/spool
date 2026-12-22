# What the tests need to know of the system that they run on.
case $(uname -s) in
    Darwin) os=darwin suffix=dylib cc=/usr/bin/clang shared="-dynamiclib" ;;
    *) os=linux suffix=so cc=${CC:-$(command -v clang || command -v cc)} shared="-shared -fPIC" ;;
esac
