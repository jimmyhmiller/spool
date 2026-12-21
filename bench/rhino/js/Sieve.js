// Sum primes up to and including the limit.
(function (n) {
    var composite = new Array(n + 1), sum = 0;
    for (var i = 2; i <= n; ++i) {
        if (!composite[i]) {
            sum += i;
            for (var j = i * i; j <= n; j += i) {
                composite[j] = true;
            }
        }
    }
    return sum;
})(input);
