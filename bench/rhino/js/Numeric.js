// Sum the first n terms of an alternating series.
(function (n) {
    var sum = 0;
    for (var i = 0; i < n; ++i) {
        sum += (i % 2 === 0 ? 1 : -1) / (2 * i + 1);
    }
    return Math.round(400000000 * sum);
})(input);
