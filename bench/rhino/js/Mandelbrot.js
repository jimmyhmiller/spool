// Return the total number of iterations over a square viewport.
(function (n) {
    var total = 0;
    for (var row = 0; row < n; ++row) {
        var cy = 2 * row / n - 1;
        for (var col = 0; col < n; ++col) {
            var cx = 2.5 * col / n - 2;
            var x = 0, y = 0, k = 0;
            while (x * x + y * y <= 4 && k < 40) {
                var next = x * x - y * y + cx;
                y = 2 * x * y + cy;
                x = next;
                ++k;
            }
            total += k;
        }
    }
    return total;
})(input);
