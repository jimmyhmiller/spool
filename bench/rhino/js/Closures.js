(function (n) {
    function offsetBy(delta) {
        return function (x) { return x + delta; };
    }
    var values = [];
    for (var i = 0; i < n; ++i) values.push((i * 71) % 157);
    return values.map(offsetBy(17))
        .filter(function (v) { return v % 3 !== 0; })
        .reduce(function (sum, v) { return sum + v * v; }, 0);
})(input);
