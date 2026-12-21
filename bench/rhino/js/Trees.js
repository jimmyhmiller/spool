(function (depth) {
    function build(d, id) {
        if (d === 0) return {id: id};
        return {left: build(d - 1, id * 2), right: build(d - 1, id * 2 + 1)};
    }
    function sum(tree) {
        return tree.left ? sum(tree.left) + sum(tree.right) : tree.id;
    }
    return sum(build(depth, 1));
})(input);
