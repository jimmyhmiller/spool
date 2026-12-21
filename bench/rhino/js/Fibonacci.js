(function (n) {
    function fib(x) {
        return x < 2 ? x : fib(x - 1) + fib(x - 2);
    }
    return fib(n);
})(input);
