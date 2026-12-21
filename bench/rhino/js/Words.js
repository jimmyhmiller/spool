// Case-insensitive word counts with dynamic object keys.
(function (n) {
    var line = "North west East west south north south EAST west";
    var counts = {}, score = 0;
    for (var i = 0; i < n; ++i) {
        var words = line.toLowerCase().split(" ");
        for (var j = 0; j < words.length; ++j) {
            var word = words[j];
            counts[word] = (counts[word] || 0) + 1;
        }
    }
    for (var key in counts) score += counts[key] * counts[key];
    return score;
})(input);
