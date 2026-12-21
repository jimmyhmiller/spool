// Parse line items, group by region, then serialize and read back a summary.
(function (n) {
    var rows = [];
    for (var i = 0; i < n; ++i) {
        rows.push('{"region":"R' + (i % 5) + '","qty":' + (1 + i % 7) +
                  ',"cents":' + (100 + (37 * i) % 900) + '}');
    }
    var lines = JSON.parse("[" + rows.join(",") + "]");
    var totals = {};
    for (var j = 0; j < lines.length; ++j) {
        var item = lines[j];
        totals[item.region] = (totals[item.region] || 0) + item.qty * item.cents;
    }
    var result = JSON.parse(JSON.stringify(totals));
    return result.R0 + 2 * result.R1 + 3 * result.R2 + 4 * result.R3 + 5 * result.R4;
})(input);
