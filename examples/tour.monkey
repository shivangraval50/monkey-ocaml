// A tour of Monkey. Run with:  monkey run examples/tour.monkey
//                       or:    monkey eval examples/tour.monkey

// --- closures and higher-order functions ---
let makeAdder = fn(x) { fn(y) { x + y } };
let addFive = makeAdder(5);
puts(addFive(10));            // 15

// --- recursion ---
let fib = fn(n) {
  if (n < 2) { n } else { fib(n - 1) + fib(n - 2) }
};
puts(fib(15));                // 610

// --- arrays and a hand-written map ---
let map = fn(arr, f) {
  let iter = fn(arr, acc) {
    if (len(arr) == 0) { acc }
    else { iter(rest(arr), push(acc, f(first(arr)))) }
  };
  iter(arr, []);
};
let squares = map([1, 2, 3, 4, 5], fn(x) { x * x });
puts(squares);                // [1, 4, 9, 16, 25]

// --- reduce ---
let reduce = fn(arr, init, f) {
  let iter = fn(arr, acc) {
    if (len(arr) == 0) { acc }
    else { iter(rest(arr), f(acc, first(arr))) }
  };
  iter(arr, init);
};
let sum = fn(arr) { reduce(arr, 0, fn(a, b) { a + b }) };
puts(sum([1, 2, 3, 4, 5]));   // 15

// --- hashes ---
let person = {"name": "Ada", "born": 1815};
puts(person["name"]);         // Ada
