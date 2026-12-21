"""Inputs shared by the standalone and adaptive Rhino benchmarks."""
from pathlib import Path

JAR = Path.home() / ".m2/repository/org/mozilla/rhino/1.7.15/rhino-1.7.15.jar"
JAR_HASH = "2427fdcbc149ca0a25ccfbb7c71b01f39ad42708773a47816cd2342861766b63"
# Each script receives 'input' in the global scope. Check the integer result
# on every invocation, including warmup.
CASES = {
    "Hello": (0, 42, "Evaluate 6 × 7"),
    "Numeric": (10000, 314149265, "Sum 10,000 alternating terms"),
    "Mandelbrot": (24, 9880, "Iterate a 24 × 24 grid up to 40 times"),
    "Fibonacci": (15, 610, "Compute fib(15) recursively"),
    "Sieve": (1500, 165040, "Sum primes through 1,500"),
    "Trees": (8, 98176, "Build and traverse a depth-8 binary tree"),
    "Closures": (256, 1910599, "Map, filter and reduce 256 values"),
    "Words": (64, 86016, "Count 576 words by string key"),
    "Orders": (64, 397805, "Parse 64 JSON rows and round-trip totals"),
}
