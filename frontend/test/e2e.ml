open OUnit2
open Native_test_support

type fixture = { name : string; source : string; expected_exit : int }

let char_fixture =
  {
    name = "character-literals";
    source =
      {|const high: char = '\xff';
const code: i32 = high;
const next = 'A' + 1;

fun after(letter: char, value: i32) => bool { return letter > value; }

fun main() => i32 {
  let letter = '\x80';
  let ascii: u8 = 'A';
  let zero: char;
  if not after(letter, -1) or not after(high, letter) { return 1; }
  if letter <= ascii or high != 255 or code != 255 { return 2; }
  if '\n' != 10 or zero != '\0' or next != 'B' { return 3; }
  let pair = (0, 42);
  return pair['\x01'];
}|};
    expected_exit = 42;
  }

let fixtures =
  [
    {
      name = "free-operands-evaluate-in-source-order";
      source =
        {|class Item {}
class Counter { let order: i32 = 0; }
fun pick(counter: Counter, item: Item, digit: i32) => Item {
  counter.order = counter.order * 10 + digit;
  return item;
}
fun main() => i32 {
  let counter = new Counter {};
  let left = new Item {}; let right = new Item {};
  let captured = 42;
  let callback: (i32) -> i32 = fn[captured](value) { return captured + value; };
  free pick(counter, left, 1), callback, pick(counter, right, 2);
  let order = counter.order;
  free counter;
  if order == 12 { return 42; }
  return 91;
}|};
      expected_exit = 42;
    };
    {
      name = "globals-preserve-integer-bit-widths";
      source =
        {|const bits: u8 = 1;
let inverted = ~bits;
const negative: i8 = -1;
const step: i8 = 1;
let shifted = negative >> step;
fun main() => i32 {
  let runtime_bits = bits;
  if inverted != ~runtime_bits { return 1; }
  if shifted != (negative >> step) { return 2; }
  return 42;
}|};
      expected_exit = 42;
    };
    {
      name = "globals-preserve-string-reference-identity";
      source =
        {|const alias = original;
const original = "shared";
let copy = alias;
fun main() => i32 {
  let local = original;
  if alias != original or copy != local { return 1; }
  copy = "different";
  if alias != original { return 2; }
  return 42;
}|};
      expected_exit = 42;
    };
    {
      name = "globals-preserve-f32-rounding-on-widening";
      source =
        {|const base: f32 = 0.1;
let widened: f64 = base;
const integer_base: f32 = 16777216;
let integer_widened: f64 = integer_base;
fun main() => i32 {
  if widened != (base as f64) { return 1; }
  if integer_widened != (integer_base as f64) { return 2; }
  return 42;
}|};
      expected_exit = 42;
    };
    {
      name = "globals-cross-functions-and-shadowing";
      source =
        {|let count = 20;
fun add() => void { count += 2; }
fun local() => i32 { let count = 20; return count; }
fun main() => i32 { add(); return count + local(); }|};
      expected_exit = 42;
    };
    {
      name = "globals-lambda-access-and-capture";
      source =
        {|let count = 20;
fun main() => i32 {
  let direct: () -> i32 = fn[]() { return count; };
  let snapshot: () -> i32 = fn[count]() { return count; };
  count += 2;
  let result = direct() + snapshot();
  free direct;
  free snapshot;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "globals-class-defaults-and-methods";
      source =
        {|let count = 20;
class Box { let value: i32 = count; fun read() => i32 { return value + count; } }
fun main() => i32 {
  let box = new Box {};
  count = 22;
  let result = box.read();
  free box;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "globals-primitive-defaults-and-strings";
      source =
        {|@C fun strcmp(left: string, right: string) => i32;
let enabled: bool;
let ratio: f64;
let number: i32;
let greeting: string;
const expected = "world";
fun main() => i32 {
  if enabled { return 1; }
  if ratio != 0.0 { return 2; }
  if number != 0 { return 3; }
  if strcmp(greeting, "") != 0 { return 4; }
  greeting = expected;
  if strcmp(greeting, "world") != 0 { return 5; }
  return 42;
}|};
      expected_exit = 42;
    };
    {
      name = "globals-wide-and-narrow-constants";
      source =
        {|const signed: i128 = -170141183460469231731687303715884105728;
const unsigned: u128 = 340282366920938463463374607431768211455;
const half: f32 = -1.5;
const answer: i32 = future + 2;
const future: i8 = 40;
let unsigned_copy = unsigned;
fun main() => i32 {
  if signed != -170141183460469231731687303715884105728 { return 1; }
  if unsigned_copy != 340282366920938463463374607431768211455 { return 2; }
  if half != -1.5 { return 3; }
  return answer as i32;
}|};
      expected_exit = 42;
    };
    {
      name = "arithmetic";
      source = "fun main() => i32 { return 5 + 3 * 4; }";
      expected_exit = 17;
    };
    {
      name = "numeric-separators";
      source = "fun main() => i32 { return 1_000_000 / 10_000; }";
      expected_exit = 100;
    };
    {
      name = "function-call";
      source =
        "fun twice(value: i32) => i32 { return value * 2; }\n\
         fun main() => i32 { return twice(9) + 1; }";
      expected_exit = 19;
    };
    {
      name = "control-flow";
      source =
        "fun main() => i32 {\n\
        \  let value = 0;\n\
        \  while value < 5 { value += 1; }\n\
        \  if value == 5 { return 23; } else { return 24; }\n\
         }";
      expected_exit = 23;
    };
    {
      name = "conditional-assignment";
      source =
        "fun main() => i32 {\n\
        \  let value = 0;\n\
        \  value = true ? 40 : 1;\n\
        \  return value + 2;\n\
         }";
      expected_exit = 42;
    };
    {
      name = "nested-conditional";
      source =
        "fun main() => i32 {\n\
        \  let outer = false;\n\
        \  let inner = true;\n\
        \  return outer ? 1 : inner ? 42 : 2;\n\
         }";
      expected_exit = 42;
    };
    {
      name = "conditional-numeric-promotion";
      source =
        "fun main() => i32 {\n\
        \  let narrow: i16 = 10;\n\
        \  let wide: u16 = 42;\n\
        \  return false ? narrow : wide;\n\
         }";
      expected_exit = 42;
    };
    {
      name = "conditional-lazy-branch";
      source =
        "@C fun exit(status: i32) => void;\n\
         fun fail() => i32 { exit(99); return 0; }\n\
         fun main() => i32 { return true ? 42 : fail(); }";
      expected_exit = 42;
    };
    {
      name = "conditional-lambda";
      source =
        "fun main() => i32 {\n\
        \  let selected: (i32) -> i32 = true ? fn(value) { return value + 2; } \
         : fn(value) { return value + 3; };\n\
        \  let result = selected(40);\n\
        \  free selected;\n\
        \  return result;\n\
         }";
      expected_exit = 42;
    };
    {
      name = "conditional-anonymous-lambda-call";
      source =
        "fun main() => i32 { return (true ? fn[](value: i32) -> i32 { return \
         value + 2; } : fn[](value: i32) -> i32 { return value + 3; })(40); }";
      expected_exit = 42;
    };
    {
      name = "for-loop";
      source =
        "fun main() => i32 {\n\
        \  let total = 0;\n\
        \  for i in 0..5 { total += i; }\n\
        \  return total;\n\
         }";
      expected_exit = 10;
    };
    {
      name = "array-foreach";
      source =
        "fun main() => i32 {\n\
        \  let values = [1, 2, 3];\n\
        \  let total = 0;\n\
        \  for value in values { total += value; }\n\
        \  return total;\n\
         }";
      expected_exit = 6;
    };
    {
      name = "object-fields";
      source =
        "class Box {\n\
        \  let left: i32 = 0;\n\
        \  let right: i32 = 0;\n\
         }\n\
         fun main() => i32 {\n\
        \  let box = new Box { left = 20, right = 24 };\n\
        \  return box.left + box.right;\n\
         }";
      expected_exit = 44;
    };
    {
      name = "array-index";
      source =
        "fun main() => i32 {\n\
        \  let values = [4, 8, 15];\n\
        \  return values[2];\n\
         }";
      expected_exit = 15;
    };
    {
      name = "capturing-lambda";
      source =
        "fun main() => i32 {\n\
        \  let scale = 12;\n\
        \  let apply: (i32, i32) -> i32 = fn[scale](left, right) {\n\
        \    return left + right * scale;\n\
        \  };\n\
        \  let result = apply(3, 4);\n\
        \  free apply;\n\
        \  return result;\n\
         }";
      expected_exit = 51;
    };
    {
      name = "mixed-integer-promotion";
      source =
        "fun main() => i32 {\n\
        \  let signed: i16 = 10;\n\
        \  let unsigned: u16 = 20;\n\
        \  return signed + unsigned;\n\
         }";
      expected_exit = 30;
    };
    {
      name = "integer-float-promotion";
      source =
        "fun main() => i32 {\n\
        \  let integer: i32 = 2;\n\
        \  let decimal: f32 = 1.5;\n\
        \  let result = integer + decimal;\n\
        \  if result > 3.0 { return result as i32; } else { return 0; }\n\
         }";
      expected_exit = 3;
    };
    {
      name = "float-loop-default-step";
      source =
        "fun main() => i32 {\n\
        \  let count = 0;\n\
        \  for value in 0.0..3.0 { count += 1; }\n\
        \  return count;\n\
         }";
      expected_exit = 3;
    };
    {
      name = "full-void-calls-through-function-values";
      source =
        "class Box { let value: i32 = 0; } fun set(box: Box, value: i32) => \
         void { box.value = value; } fun main() => i32 { let box = new Box {}; \
         let setter = set; setter(box, 40); let add = fn[box](value: i32) -> \
         void { box.value += value; }; add(2); free add; let result = \
         box.value; free box; return result; }";
      expected_exit = 42;
    };
    {
      name = "returned-lambda-full-application";
      source =
        "fun make(offset: i32) => (i32, i32) -> i32 { return fn[offset](left, \
         right) { return offset + left + right; }; } fun main() => i32 { let \
         add = make(10); let result = add(20, 12); free add; return result; }";
      expected_exit = 42;
    };
    {
      name = "returned-lambda-immediate-full-application";
      source =
        "fun make() => (i32, i32) -> i32 { return fn(left, right) { return \
         left + right; }; } fun main() => i32 { return make()(20, 22); }";
      expected_exit = 42;
    };
    {
      name = "function-parameter-full-application";
      source =
        "fun apply(f: (i32) -> i32, value: i32) => i32 { return f(value); } \
         fun main() => i32 { let increment = fn[](value: i32) -> i32 { return \
         value + 1; }; let result = apply(increment, 41); free increment; \
         return result; }";
      expected_exit = 42;
    };
    {
      name = "full-call-arguments-evaluate-once-in-order";
      source =
        "class Counter { let value: i32 = 0; fun next() => i32 { value += 1; \
         return value; } } fun digits(a: i32, b: i32, c: i32) => i32 { return \
         a * 100 + b * 10 + c; } fun main() => i32 { let counter = new Counter \
         {}; let result = digits(counter.next(), counter.next(), \
         counter.next()); free counter; return result; }";
      expected_exit = 123;
    };
    {
      name = "prototype-function-value-full-call";
      source =
        "@C fun abs(value: i32) => i32; fun main() => i32 { let absolute = \
         abs; return absolute(-42); }";
      expected_exit = 42;
    };
    {
      name = "prototype-definition";
      source =
        "fun identity(value: i32) => i32;\n\
         fun identity(value: i32) => i32 { return value; }\n\
         fun main() => i32 { return identity(7); }";
      expected_exit = 7;
    };
    {
      name = "function-reassignment-through-if";
      source =
        "fun add(left: i32, right: i32) => i32 { return left + right; }\n\
         fun main() => i32 {\n\
        \  let f: (i32) -> i32 = fn(value) { return add(1, value); };\n\
        \  if true { f = fn(value) { return add(2, value); }; }\n\
        \  let result = f(40);\n\
        \  free f;\n\
        \  return result;\n\
         }";
      expected_exit = 42;
    };
    {
      name = "function-reassignment-through-loop";
      source =
        "fun add(left: i32, right: i32) => i32 { return left + right; }\n\
         fun main() => i32 {\n\
        \  let f: (i32) -> i32 = fn(value) { return add(1, value); };\n\
        \  let count = 0;\n\
        \  while count < 1 {\n\
        \    f = fn(value) { return add(2, value); };\n\
        \    count += 1;\n\
        \  }\n\
        \  let result = f(40);\n\
        \  free f;\n\
        \  return result;\n\
         }";
      expected_exit = 42;
    };
    {
      name = "function-reassignment-through-either-branch";
      source =
        "fun add(left: i32, right: i32) => i32 { return left + right; }\n\
         fun select(use_two: bool) => i32 {\n\
        \  let f: (i32) -> i32 = fn(value) { return add(0, value); };\n\
        \  if use_two { f = fn(value) { return add(2, value); }; } else { f = \
         fn(value) { return add(3, value); }; }\n\
        \  let result = f(40);\n\
        \  free f;\n\
        \  return result;\n\
         }\n\
         fun main() => i32 { return select(true) + select(false); }";
      expected_exit = 85;
    };
  ]

let generic_fixtures =
  [
    {
      name = "bounded-generics-preserve-concrete-and-interface-dispatch";
      source =
        Core.In_channel.read_all
          (executable_path "../../../test/fixtures/generic_constraints.bl");
      expected_exit = 42;
    };
    {
      name = "generic-class-array-string-and-function-arguments";
      source =
        {|class Box<T> { let value: T; }
class Token<F> { fun apply(f: F) => F { return f; } }
@C fun strcmp(left: string, right: string) => i32;
fun main() => i32 {
  let array = [20, 22];
  let box = new Box<[i32; 2]> { value = array };
  let text = new Box<string> { value = "blink" };
  let token = new Token<(i32) -> i32> {};
  let callback: (i32) -> i32 = fn[](x) { return x; };
  if strcmp(text.value, "blink") != 0 { return 1; }
  let result = token.apply(callback)(box.value[0] + box.value[1]);
  free callback, token, text, box;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "generic-class-defaults-preserve-side-effects";
      source =
        {|let counter: i32 = 0;
fun next() => i32 { counter += 1; return counter; }
class Box<T> { let order = next(); let item: T; }
class Pair { let first: i32; let second: i32; }
fun main() => i32 {
  let first = new Box<i32> { item = 40 };
  let second = new Box<bool> { item = true, order = 99 };
  let third = new Box<i32> { item = 0 };
  if counter != 2 or first.order != 1 or second.order != 99 or third.order != 2 { return 1; }
  let result = first.item + third.order;
  counter = 0;
  let callback: () -> i32 = next;
  let ordered = new Pair { first = callback(), second = next() };
  if ordered.first != 1 or ordered.second != 2 or counter != 2 { return 2; }
  free callback, ordered, first, second, third;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "generic-class-functions-methods-and-constructor";
      source =
        {|class Box<T> {
  let value: T;
  fun get() => T { return value; }
  fun copy() => Box<T> { return new Box<T> { value = value }; }
}
fun wrap<T>(value: T) => Box<T> { return new Box<T> { value = value }; }
fun read<T>(value: Box<T>) => T { return value.get(); }
fun main() => i32 {
  let first = wrap(40); let second = wrap(true); let copy = first.copy();
  let f: (Box<i32>) -> i32 = read;
  let result = f(copy) + 2;
  free f, first, second, copy;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "generic-class-nested-recursive-interface-and-lambda";
      source =
        {|interface Counter { let count: i32; fun value() => i32; }
class Node<T> {
  let value: T;
  let next: Node<T> = null;
}
class Counted<T> impl Counter {
  let count: i32 = 40;
  let item: T;
  fun value() => i32 { return count; }
}
fun main() => i32 {
  let node = new Node<i32> { value = 2 };
  let nested = new Node<Node<i32>> { value = node };
  let concrete = new Counted<Node<Node<i32>>> { item = nested };
  let alias: Counter = concrete;
  let read: () -> i32 = fn[nested]() { return nested.value.value; };
  alias.count += read();
  let result = alias.value();
  free read, concrete, nested, node;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "generic-class-default-constructor-and-shift-precedence";
      source =
        {|class Box<T> {
  let value: T;
  fun Box() => Box<T> { let initial: T; return new Box<T> { value = initial }; }
}
fun main() => i32 {
  let box: Box<i32>;
  box.value = 8 >> 1 + 1;
  if box.value != 5 or (1 + 8 >> 1) != 5 or (16 >>> 1 >> 1) != 4 or not (8 > 4) { return 1; }
  free box;
  return 42;
}|};
      expected_exit = 42;
    };
    {
      name = "generic-functions-and-values";
      source =
        {|fun identity<T>(value: T) => T { return value; }
fun apply<T,U>(f: (T) -> U, value: T) => U { return f(value); }
fun main() => i32 {
  let f: (i32) -> i32 = identity;
  let x: i64 = identity(42);
  let s = identity("hello");
  let result = f(apply(identity, x as i32));
  free f;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "generic-return-context-and-recursion";
      source =
        {|fun zero<T>() => T { return 0; }
fun left<T>(value: T, n: i32) => T {
  if n == 0 { return value; }
  return right(value, n - 1);
}
fun right<U>(value: U, n: i32) => U { return left(value, n); }
fun main() => i32 { let x: i64 = zero(); return left(42, 4) + (x as i32); }
|};
      expected_exit = 42;
    };
    {
      name = "generic-aggregate-signatures";
      source =
        {|class Box { let value: i32; }
fun identity<T>(value: T) => T { return value; }
fun first<T>(values: [T; 2]) => T { return values[0]; }
fun main() => i32 {
  let box = new Box { value = 42 };
  let boxes = [box, box];
  let result = identity(first(boxes)).value;
  free box;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "generic-array-values-and-callbacks";
      source =
        {|fun identity<T>(value: T) => T { return value; }
fun apply<T>(f: (T) -> T, value: T) => T { return f(value); }
fun first<T>(values: [T; 2]) => T { return values[0]; }
fun capture<T>(value: T) => () -> T {
  let copy: T = value;
  return fn[copy]() { return copy; };
}
fun main() => i32 {
  let values = [20, 22];
  let f: ([i32; 2]) -> [i32; 2] = identity;
  let direct = identity(values);
  let indirect = f(direct);
  let callback = apply(identity, indirect);
  let matrix = [[20, 22], [22, 20]];
  let nested = apply(identity, matrix);
  let closure = capture(callback);
  let captured = closure();
  let result = first(captured) + first(nested[1]);
  free closure;
  free f;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "generic-class-values-and-callbacks";
      source =
        {|class Box { let value: i32; }
fun identity<T>(value: T) => T { return value; }
fun apply<T>(f: (T) -> T, value: T) => T { return f(value); }
fun main() => i32 {
  let box = new Box { value = 42 };
  let f: (Box) -> Box = identity;
  let result = apply(identity, f(box)).value;
  free f;
  free box;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "generic-lambda-types-and-side-effects";
      source =
        {|let count = 0;
fun next() => i32 { count += 1; return 40; }
fun identity<T>(value: T) => T { return value; }
fun capture<T>(value: T) => () -> T {
  let copy: T = value;
  return fn[copy]() { return copy; };
}
fun main() => i32 {
  let f = capture(identity(next()));
  let result = f() + count + count;
  free f;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "generic-void-and-inline";
      source =
        {|let count = 0;
inline fun identity<T>(value: T) => T { return value; }
fun consume<T>(value: T) { count += 1; }
fun main() => i32 { consume(1); consume("hello"); return identity(40) + count; }
|};
      expected_exit = 42;
    };
  ]

let test_fixture ?(optimization = "-O0") ?(check_ir = fun _ -> ())
    ?(run = compile_and_run) fixture test_context =
  in_temp_dir
    ~prefix:("blink-" ^ fixture.name ^ "-")
    test_context
    (fun () ->
      Core.Out_channel.write_all "program.bl" ~data:fixture.source;
      assert_success_silently "Blink compiler"
        (compiler_command ~options:[ optimization ] "program.bl");
      check_ir (Core.In_channel.read_all "new_output.ll");
      run ~expected_exit:fixture.expected_exit)

let unique_fixture =
  {
    name = "unique-cleanup";
    source =
      {|class Item { let tag: i32; }
let calls = 0;
fun move(n: i32) => i32 { calls += 1; return n; }
fun finish() {
  let last = unique Item { tag = 8 };
}
fun pick(stop: bool) => i32 {
  let original = unique Item { tag = 1 };
  let outer = move original;
  if stop {
    let result = unique Item { tag = 2 };
    return move(result.tag + outer.tag);
  }
  for n in 0..3 {
    let item = unique Item { tag = n + 3 };
    if n == 0 {
      let nested = unique Item { tag = 9 };
      continue;
    }
    if n == 2 { break; }
    outer.tag += item.tag;
  }
  for n in [6,7] {
    let item = unique Item { tag = n };
    if n == 6 { continue; } else { break; }
  }
  finish();
  return outer.tag;
}
fun main() => i32 {
  if pick(true) != 3 or calls != 1 { return 1; }
  if pick(false) != 5 { return 2; }
  return 42;
}|};
    expected_exit = 42;
  }

let transfer_fixture =
  {
    name = "unique-parameter-and-result";
    source =
      {|class User { let age: i32; }
type Owner = Unique<User>;
fun make(age: i32) => Owner { return unique User { age = age }; }
fun pass<T>(v: Unique<T>) => Unique<T> { return move v; }
fun choose(flag: bool) => Unique<User> {
  let a: Owner = make(20);
  let b = unique User { age = 22 };
  if flag { return move a; }
  return move b;
}
fun read(value: Owner) => i32 { return value.age; }
fun sum(age: i32, value: Owner) => i32 { return age + value.age; }
fun take(value: Owner) { value.age += 1; }
fun maybe(a: Owner, b: Owner, n: i32) {
  if n == 0 { take(move a); }
  else { if n == 1 { take(move a); } }
}
fun main() => i32 {
  let first: Unique<User> = pass(choose(true));
  let second = choose(false);
  let answer = read(move first) + read(move second);
  pass(make(3));
  take(unique User { age = 4 });
  maybe(make(6), make(70), 0);
  maybe(make(8), make(90), 1);
  maybe(make(10), make(11), 2);
  let last = make(12);
  if sum(last.age, move last) != 24 { return 1; }
  return answer;
}|};
    expected_exit = 42;
  }

let reassignment_fixture =
  {
    name = "unique-reassignment";
    source =
      {|class Item { let tag: i32; }
type Owner = Unique<Item>;
let calls = 0;
fun make(n: i32) => Owner {
  calls += 1;
  return unique Item { tag = n };
}
fun take(x: Owner) {}
fun read(x: Owner) => i32 { return x.tag; }
fun refresh(x: Owner) => Owner {
  x = unique Item { tag = x.tag + 1 };
  return move x;
}
fun branch(flag: bool) {
  let a = unique Item { tag = 1 };
  if flag { take(move a); }
  take(unique Item { tag = 2 });
  a = unique Item { tag = 3 };
  take(move a);
}
fun repeat(n: i32) {
  let a = unique Item { tag = 4 };
  for i in read(move a)..n {
    a = unique Item { tag = i + 1 };
    continue;
  }
  a = unique Item { tag = 7 };
  for j in [read(move a), 8] {
    a = unique Item { tag = j + 1 };
  }
}
fun main() => i32 {
  branch(true);
  branch(false);
  repeat(4);
  repeat(6);
  let a: Owner = make(17);
  a = make(a.tag + 1);
  let b = move a;
  a = unique Item { tag = 19 };
  b = move a;
  b = refresh(move b);
  a = make(b.tag + 2);
  if calls != 3 { return 1; }
  return a.tag + b.tag;
}|};
    expected_exit = 42;
  }

let loop_ownership_fixture =
  {
    name = "unique-loop-transfers";
    source =
      {|class Item { let tag: i32; }
type Owner = Unique<Item>;
fun make(n: i32) => Owner { return unique Item { tag = n }; }
fun take(item: Owner) {}
fun read(item: Owner) => i32 { return item.tag; }
fun bump(item: Owner) => Owner {
  item.tag += 1;
  return move item;
}
fun check(item: Owner) => bool { return item.tag < 12; }
fun leave(flag: bool) {
  let item = make(1);
  while flag {
    let local = move item;
    break;
  }
  take(make(2));
  item = make(3);
}
fun consumeTest(stop: bool) {
  let item = make(10);
  let next = 11;
  while check(move item) {
    item = make(next);
    if stop { break; }
    next += 1;
    continue;
  }
}
fun cycle() {
  let item = make(4);
  for i in 0..3 {
    item = make(i + 5);
    if i != 1 { take(move item); continue; }
  }
  take(make(8));
}
fun bounds() => i32 {
  let stride = make(1);
  let bound = make(3);
  let sum = 0;
  for i in stride.tag..bound.tag by read(move stride) {
    sum += i;
    bound = make(2);
    continue;
  }
  return sum;
}
fun main() => i32 {
  cycle();
  if bounds() != 1 { return 1; }
  leave(true);
  leave(false);
  consumeTest(true);
  consumeTest(false);
  let user = make(36);
  for i in 0..3 {
    let local = move user;
    user = bump(move local);
    if i == 1 { continue; }
  }
  for i in [1, 2] {
    while true {
      user = bump(move user);
      break;
    }
    if i == 1 { continue; }
    user = bump(move user);
  }
  return user.tag;
}|};
    expected_exit = 42;
  }

let aggregate_fixture =
  {
    name = "owned-aggregates";
    source =
      {|let trace = 0;
let visits = 0;
class Item {
    let tag: i32;
    fun drop() { trace = trace * 10 + this.tag; }
}
type Pair = (Unique<Item>, i32);
fun make(tag: i32) => Unique<Item> { return unique Item { tag = tag }; }
fun pair(tag: i32) => Pair { return (make(tag), 42); }
fun pass<T>(a: T) => T { return move a; }
fun consume(p: Pair) {}
fun tuples(flag: bool) {
    let a = pair(1);
    if flag { consume(move a); }
    a = (make(2), 42);
    let p = (pass(move a), make(3));
    let ((x, score), _) = move p;
    x.tag += score - 42;
    pair(4);
}
fun position() => i32 { visits += 1; return 0; }
fun heap(users: Unique<[Unique<Item>; 2]>) {
    users[position()] = make(7);
    users[1].tag += 1;
}
fun arrays() {
    let first = make(5);
    let users = unique [move first, make(5)];
    heap(move users);
    let local: [Unique<Item>; 2] = [make(8), make(9)];
    let other = move local;
    other[0].tag += 0;
}
class Holder {
    let items: Unique<[Pair; 2]>;
    fun drop() { this.items[0][0].tag += 1; }
}
fun nested() {
    let holder = unique Holder { items = unique [pair(1), pair(3)] };
    holder.items[1] = (make(4), 0);
    let both = (make(5), (make(6), make(7)));
}
fun loop(stop: bool) {
    let a = pair(1);
    for i in 0..3 {
        if stop { consume(move a); break; }
        consume(move a);
        a = pair(i + 2);
        continue;
    }
}
fun main() => i32 {
    tuples(false);
    if trace != 1342 { return 1; }
    trace = 0;
    tuples(true);
    if trace != 1342 { return 2; }
    trace = 0;
    arrays();
    if trace != 56798 or visits != 1 { return 3; }
    trace = 0;
    nested();
    if trace != 376542 { return 4; }
    trace = 0;
    loop(false);
    loop(true);
    if trace != 12341 { return 5; }
    return 42;
}|};
    expected_exit = 42;
  }

let destructor_fixture =
  {
    name = "user-destructors";
    source =
      {|let trace = 0;
class Leaf {
    let tag: i32;
    fun drop() {
        trace = trace * 10 + this.tag;
        this.tag += 10;
    }
}
class Box<T> {
    let tag: i32;
    let leaf: Unique<Leaf>;
    let values: Unique<[T; 1]>;
    fun drop() {
        trace = trace * 10 + tag;
        let local = unique Leaf { tag = this.values[0] };
        this.leaf.tag += tag;
        if tag == 3 { return; }
        trace = 0;
    }
}
fun consume(box: Unique<Box<i32>>) {}
fun main() => i32 {
    let raw = new Leaf { tag = 9 };
    free raw;
    let first = unique Leaf { tag = 1 };
    let second = move first;
    second = unique Leaf { tag = 2 };
    let box = unique Box<i32> { tag = 3, leaf = move second, values = unique [4] };
    consume(move box);
    if trace == 1345 { return 42; }
    return 1;
}|};
    expected_exit = 42;
  }

let owned_fields_fixture =
  {
    name = "owned-fields";
    source =
      {|class Leaf { let tag: i32; }
class Branch<T> {
    let tag: i32;
    let leaf: Unique<Leaf>;
    let values: Unique<[T; 2]>;
}
type Tree = Unique<Branch<i32>>;
class Root { let tag: i32; let branch: Tree; }
fun branch(n: i32) => Tree {
    let leaf = unique Leaf { tag = n + 1 };
    return unique Branch<i32> {
        tag = n, values = unique [n + 2, 20], leaf = move leaf
    };
}
fun consume(root: Unique<Root>) => i32 {
    root.branch.leaf.tag += 1;
    root.branch.values[1] += 1;
    return root.branch.leaf.tag + root.branch.values[1];
}
fun conditional(flag: bool) {
    let b = branch(1);
    if flag { let r = unique Root { tag = 0, branch = move b }; }
}
fun main() => i32 {
    conditional(true);
    conditional(false);
    branch(1);
    let root = unique Root { tag = 4, branch = branch(5) };
    root.branch = branch(root.branch.leaf.tag + 4);
    root.branch.values = unique [13, root.branch.values[1]];
    root.branch.leaf = unique Leaf { tag = root.branch.leaf.tag + 9 };
    return consume(move root);
}|};
    expected_exit = 42;
  }

let unique_array_fixture =
  {
    name = "unique-fixed-arrays";
    source =
      {|type Pair = Unique<[i32; 2]>;
fun make(n: i32) => Pair { return unique [n, n + 1]; }
fun pass<T>(a: Unique<[T; 2]>) => Unique<[T; 2]> { return move a; }
fun take(a: Pair) {}
fun branch(flag: bool) {
    let a = make(1);
    if flag { take(move a); }
    take(unique [2, 0]);
    a = unique [3, 0];
}
fun sum(a: Pair) => i32 {
    let total = 0;
    for x in a { total += x; }
    return total;
}
fun main() => i32 {
    branch(true);
    branch(false);
    let a = unique [20, 21];
    let b: Pair = pass(move a);
    b[1] += 1;
    a = unique [];
    a[0] = 4;
    a[1] = b[0];
    a = unique [a[0] + 1, a[1]];
    make(6);
    for i in 0..2 { b = pass(move b); }
    return sum(move b);
}|};
    expected_exit = 42;
  }

let borrowed_array_fixture =
  {
    name = "borrowed-unique-array";
    source =
      {|type Pair = [i32; 2];
fun first<T>(values: &[T; 2]) => T { return values[0]; }
fun sum(values: &Pair) => i32 {
    let total = 0;
    for value in values { total += value; }
    return total;
}
fun forward(values: &Pair) => i32 { return sum(&values); }
fun bump(values: &mut [i32; 2]) { values[0] += 1; }
fun update(values: &mut Pair) { bump(&mut values); }
fun main() => i32 {
    let values = unique [20, 21];
    if first(&values) != 20 { return 1; }
    if forward(&values) != 41 { return 2; }
    update(&mut values);
    return forward(&values);
}|};
    expected_exit = 42;
  }

let unique_fixtures =
  [
    {
      name = "borrowed-arrays-of-owners";
      source =
        {|let drops = 0;
class User {
    let tag: i32;
    let age: i32;
    fun drop() { drops = drops * 10 + this.tag; }
}
fun make(tag: i32, age: i32) => Unique<User> {
    return unique User { tag = tag, age = age };
}
fun total(users: &[Unique<User>; 2]) => i32 {
    let sum = 0;
    for &user in users { sum += user.age; }
    return sum;
}
fun replace<T>(items: &mut [Unique<T>; 2], item: Unique<T>) {
    items[0] = move item;
}
fun update(users: &mut [Unique<User>; 2], tag: i32) => i32 {
    for &mut user in users { user.age += 1; }
    let next = make(tag, users[0].age);
    replace(&mut users, move next);
    return total(&users);
}
fun run() => i32 {
    let local = [make(1, 9), make(2, 10)];
    let heap = unique [make(3, 9), make(4, 10)];
    if update(&mut local, 5) != 21 or drops != 1 { return 1; }
    if update(&mut heap, 6) != 21 or drops != 13 { return 2; }
    return total(&local) + total(&heap);
}
fun main() => i32 {
    let result = run();
    if drops != 134625 { return 3; }
    return result;
}|};
      expected_exit = 42;
    };
    {
      name = "borrowed-array-iteration";
      source =
        {|let drops = 0;
class User {
    let tag: i32;
    let age: i32;
    fun drop() { drops = drops * 10 + this.tag; }
}
fun make(tag: i32, age: i32) => Unique<User> {
    return unique User { tag = tag, age = age };
}
fun add(user: &mut User, bonus: &User) { user.age += bonus.age; }
fun run() => i32 {
    let users = unique [make(1, 19), make(2, 19), make(3, 2)];
    let bonuses = [make(4, 1)];
    for &mut user in users {
        for &bonus in bonuses { add(&mut user, &bonus); }
        if user.tag == 1 { continue; }
        break;
    }
    if drops != 0 or users[2].age != 2 { return 1; }
    let total = 0;
    for &user in users {
        total += user.age;
        if user.tag == 3 { return total; }
    }
    return 2;
}
fun main() => i32 {
    let result = run();
    if drops != 4321 { return 3; }
    return result;
}|};
      expected_exit = 42;
    };
    {
      name = "borrowed-parameters";
      source =
        {|let drops = 0;
class User {
    let age: i32;
    fun drop() { drops += 1; }
}
class Family {
    let a: Unique<User>;
    let b: Unique<User>;
}
fun age(u: &User) => i32 { return u.age; }
fun birthday(u: &mut User) { u.age += 1; }
fun forward(u: &mut User) => i32 {
    birthday(&mut u);
    return age(&u);
}
fun sum(a: &User, b: &User) => i32 { return a.age + b.age; }
fun inspect<T>(x: &T) {}
fun update(a: &mut User, b: &User) { a.age += b.age; }
fun change(f: &mut Family) {
    update(&mut f.a, &f.b);
    f.b = unique User { age = age(&f.a) };
}
fun run() => i32 {
    let u = unique User { age = 18 };
    inspect(&u);
    birthday(&mut u);
    if forward(&mut u) != 20 or drops != 0 { return 1; }
    let f = unique Family { a = move u, b = unique User { age = 1 } };
    change(&mut f);
    if drops != 1 { return 2; }
    return sum(&f.a, &f.a);
}
fun main() => i32 {
    let result = run();
    if drops != 3 { return 3; }
    return result;
}|};
      expected_exit = 42;
    };
    {
      name = "unique-function-values";
      source =
        {|class User { let age = 40; }
type Owner = Unique<User>;
fun inc(a: Owner) => Owner {
  a.age += 1;
  return move a;
}
fun main() => i32 {
  let f: (Owner) -> Owner = inc;
  let g = fn(x: Owner) -> Owner { x.age += 1; return move x; };
  let h: (Owner) -> i32 = fn(v) { return v.age; };
  let age = h(g(f(unique User {})));
  free f, g, h;
  return age;
}|};
      expected_exit = 42;
    };
    {
      name = "unique-closure-and-specialization";
      source =
        {|class Box<T> { let value: T; }
fun read<T>(x: T) => T {
  let item = unique Box<T> { value = x };
  return item.value;
}
fun main() => i32 {
  let outer = unique Box<i32> { value = 20 };
  let f: () -> i32 = fn() {
    let outer = unique Box<i32> { value = read(22) };
    const result = move outer;
    return result.value;
  };
  let answer = f();
  free f;
  return outer.value + answer;
}|};
      expected_exit = 42;
    };
    {
      name = "unique-nested-ranges";
      source =
        {|class Point { let x: i32; }
fun main() => i32 {
  let total = 0;
  for i in 4..0 by -2 {
    let a = unique Point { x = i };
    for j in 0..3 {
      let b = unique Point { x = j };
      if j == 0 { continue; }
      total += a.x * b.x;
      break;
    }
    continue;
  }
  if total == 6 { return 42; }
  return 1;
}|};
      expected_exit = 42;
    };
  ]

(* At O0 each allocation survives. Observe its tag just before the real
   free to check order and multiplicity across early exits and fallthrough. *)
let test_drop_order ?check_ir fixture expected =
  let run ~expected_exit =
    Core.Out_channel.write_all "observe.c"
      ~data:
        {|#include <stdio.h>
void __real_free(void *);
void __wrap_free(void *p) {
  printf("%d ", *(int *)p);
  __real_free(p);
}
|};
    link_native ~inputs:[ "observe.c"; "-Wl,--wrap=free" ] ();
    assert_exit_code expected_exit "timeout 10 ./program > tags";
    assert_equal ~printer:Fun.id expected (Core.In_channel.read_all "tags")
  in
  test_fixture ?check_ir ~run fixture

let test_rejection ?options ~expected source test_context =
  in_temp_dir ~prefix:"blink-rejection-" test_context (fun () ->
      Core.Out_channel.write_all "program.bl" ~data:source;
      assert_compiler_error ~expected (compiler_command ?options "program.bl"))

let test_move_diagnostic =
  test_rejection ~options:[ "-check-only" ]
    ~expected:
      [
        "Ownership Error:";
        "program.bl:5:10";
        "Use of moved owner a";
        "program.bl[4.11-4.17]";
      ]
    {|class User { let age = 20; }
fun main() => i32 {
  let a = unique User {};
  let b = move a;
  return a.age;
}|}

let test_heap_array test_context =
  let fixture =
    {
      name = "heap-array-escapes-function";
      source =
        {|fun make() => [i32; 3] { return new [20, 21, 0]; }
fun use_stack() => i32 {
  let values = [-1, -2, -3];
  return values[0] + values[1] + values[2];
}
fun main() => i32 {
  let values = make();
  let alias = values;
  if use_stack() != -6 { return 1; }
  alias[2] = 1;
  let result = values[0] + values[1] + values[2];
  free values;
  return result;
}|};
      expected_exit = 42;
    }
  in
  List.iter
    (fun optimization ->
      let check_ir ir =
        if optimization = "-O0" then (
          assert_bool "new array literals must allocate on the heap"
            (Core.String.is_substring ir ~substring:"call ptr @malloc(");
          assert_bool "ordinary array literals must still allocate on the stack"
            (Core.String.is_substring ir ~substring:"alloca [3 x i32]"))
      in
      test_fixture ~optimization ~check_ir fixture test_context)
    optimization_levels

let test_underapplication name =
  name
  >:: test_rejection
        ~expected:[ "invalid number of arguments"; "program.bl" ]
        (List.assoc name Call_arity_fixtures.underapplication)

let generic_interface_fixtures =
  [
    {
      name = "generic-interface-concrete-inference-fields-and-distinct-layouts";
      source =
        {|interface State<T> { let item: T; fun get() => T; fun set(x: T); }
class First<T> impl State<T> {
  let padding: bool = false; let item: T;
  fun get() => T { return item; }
  fun set(x: T) { item = x; }
}
class Second impl State<i32> {
  let item = 20; let padding: i64 = 0;
  fun get() => i32 { return item; }
  fun set(x: i32) { item = x; }
}
fun read<T>(x: State<T>) => T { return x.get(); }
fun write<T>(x: State<T>, value: T) { x.set(value); }
fun main() => i32 {
  let first = new First<i32> { item = 19 };
  let second = new Second {};
  let view: State<i32> = first;
  view.item += 1;
  write(second, 22);
  let flag = new First<bool> { item = true };
  if not read(flag) { return 1; }
  let result = read(first) + read(second);
  let alias: State<i32> = first;
  if view != alias { return 2; }
  free first, second, flag;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "generic-interface-nested-aggregate-arguments-returns-and-closures";
      source =
        {|interface Value<T> { const item: T; fun get() => T; }
class Box<T> impl Value<T> { let item: T; fun get() => T { return item; } }
interface Echo<T> { fun echo(x: Value<T>) => Value<T>; }
class Echoer<T> impl Echo<T> { fun echo(x: Value<T>) => Value<T> { return x; } }
fun read<T>(x: Value<T>) => T { return x.get(); }
fun echo<T>(e: Echo<T>, x: Value<T>) => Value<T> { return e.echo(x); }
fun main() => i32 {
  let inner: Value<i32> = new Box<i32> { item = 42 };
  let outer = new Box<Value<i32>> { item = inner };
  let e = new Echoer<i32> {};
  let callback: (Value<i32>) -> i32 = read;
  let captured: () -> i32 = fn[inner]() { return inner.item; };
  let result = callback(echo(e, read(outer)));
  if captured() != result { return 1; }
  free callback, captured, inner, outer, e;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "generic-interface-array-mapping-and-signature-reordering";
      source =
        {|interface Value<T> { fun get() => T; }
class Pair<T> impl Value<[T; 2]> { let items: [T; 2]; fun get() => [T; 2] { return items; } }
interface Mapping<A, B> { fun apply(x: A) => B; }
class Mapper<X, Y> impl Mapping<Y, X> { let result: X; fun apply(x: Y) => X { return result; } }
fun read<T>(x: Value<T>) => T { return x.get(); }
fun apply<A, B>(m: Mapping<A, B>, x: A) => B { return m.apply(x); }
fun main() => i32 {
  let pair = new Pair<i32> { items = [40, 2] };
  let mapper = new Mapper<i32, bool> { result = 2 };
  let result = read(pair)[0] + apply(mapper, true);
  free pair, mapper;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name =
        "generic-interface-discovery-null-defaults-and-recursive-signatures";
      source =
        {|interface Link<T> { let next: Link<T>; fun get() => T; }
class Node<T> impl Link<T> { let next: Link<T> = null; let item: T; fun get() => T { return item; } }
fun make<T>(item: T) => Node<T> {
  let x: Link<T> = new Node<T> { item = item };
  return new Node<T> { item = x.get(), next = x };
}
fun main() => i32 {
  let node = make(42);
  let view: Link<i32> = node;
  if view.next.next != null { return 1; }
  let empty: Link<bool>;
  if empty != null { return 2; }
  let result = view.next.get();
  free view.next, node;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "generic-interface-function-type-specialization-and-receiver-order";
      source =
        {|class Counter { let count = 0; }
interface Mapping<A, B> { fun apply(x: A) => B; }
class Mapper impl Mapping<(i32) -> i32, i32> {
  fun apply(f: (i32) -> i32) => i32 { return f(40); }
}
fun pick(counter: Counter, mapper: Mapper) => Mapper { counter.count += 1; return mapper; }
fun run<A, B>(mapper: Mapping<A, B>, x: A) => B { return mapper.apply(x); }
fun main() => i32 {
  let counter = new Counter {}; let mapper = new Mapper {};
  let result = run(pick(counter, mapper), fn[counter](x: i32) -> i32 { return x + counter.count + 1; });
  if counter.count != 1 { return 1; }
  free counter, mapper;
  return result;
}|};
      expected_exit = 42;
    };
  ]

let interface_fixtures =
  [
    {
      name = "interface-mutable-reference-fields-rebind-original-storage";
      source =
        {|@C fun strcmp(left: string, right: string) => i32;
interface Child { let value: i32; }
class Leaf impl Child { let value = 0; }
class Box { let value = 0; }
interface Mutable {
  let name: string;
  let values: [i32; 2];
  let box: Box;
  let child: Child;
}
class Storage impl Mutable {
  let child: Child = null;
  let box: Box = null;
  let values: [i32; 2] = [0, 0];
  let name = "old";
}
fun replace(target: Mutable, name: string, values: [i32; 2], box: Box,
            child: Child) => void {
  target.name = name;
  target.values = values;
  target.box = box;
  target.child = child;
}
fun main() => i32 {
  let storage = new Storage {}; let target: Mutable = storage;
  let box = new Box {}; let leaf = new Leaf {}; let values = [0, 0];
  replace(target, "new", values, box, leaf);
  if strcmp(storage.name, "new") != 0 { return 1; }
  if storage.box != box { return 2; }
  target.box.value = 20;
  target.child.value = 21;
  target.values[1] = 1;
  if storage.child.value != 21 or storage.values[1] != 1 { return 3; }
  if values[1] != 1 { return 4; }
  let result = box.value + leaf.value + values[1];
  free storage, box, leaf;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-fields-use-concrete-layout-and-method-slots";
      source =
        {|@C fun strcmp(left: string, right: string) => i32;
interface State {
  let count: i32;
  let enabled: bool;
  let weight: f64;
  let ratio: f32;
  const label: string;
  fun value() => i32;
}
class First impl State {
  let enabled = false;
  let count = 10;
  const label = "first";
  let ratio: f32 = 0.0;
  let weight: f64 = 0.5;
  fun value() => i32 { return count + (weight as i32); }
}
class Second impl State {
  let weight: f64 = 0.5;
  let label = "second";
  let ratio: f32 = 0.0;
  let count = 10;
  let enabled = false;
  fun value() => i32 { return count + (weight as i32); }
}
fun update(item: State) => i32 {
  item.count += 10;
  item.enabled = not item.enabled;
  item.weight += 0.5;
  item.ratio = 1.25;
  return item.value();
}
fun main() => i32 {
  let first = new First {}; let second = new Second {};
  let left: State = first; let right: State = second;
  let result = update(left) + update(right);
  if first.count != 20 or second.count != 20 { return 1; }
  if not first.enabled or not right.enabled { return 2; }
  if left.weight != 1.0 or second.ratio != 1.25 { return 3; }
  if strcmp(left.label, "first") != 0 { return 4; }
  if strcmp(right.label, "second") != 0 { return 5; }
  free first, second;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-field-only-nested-references-and-shallow-const";
      source =
        {|interface Child { let value: i32; }
class Leaf impl Child { let value = 10; }
class Box { let count = 10; }
interface Holder {
  const box: Box;
  const peer: Child;
  const values: [i32; 2];
  let selected: Child;
}
class Storage impl Holder {
  let selected: Child;
  const values: [i32; 2] = [1, 2];
  const peer: Child = null;
  const box: Box = new Box {};
}
fun main() => i32 {
  let box = new Box {}; let leaf = new Leaf {};
  let peer: Child = leaf;
  let storage = new Storage { box = box, peer = peer, selected = peer };
  let holder: Holder = storage;
  holder.box.count += 10;
  holder.peer.value += 5;
  holder.values[1] += 5;
  let replacement = new Leaf { value = 42 };
  holder.selected = replacement;
  if box.count != 20 or leaf.value != 15 { return 1; }
  if storage.values[1] != 7 { return 2; }
  if storage.selected.value != 42 { return 3; }
  let result = holder.selected.value;
  free storage, box, leaf, replacement;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-field-receiver-index-and-rhs-evaluated-once";
      source =
        {|let order = 0;
class Box { let count = 10; }
interface State { let count: i32; const values: [i32; 2]; let box: Box; }
class Storage impl State {
  let count = 0; const values: [i32; 2] = [0, 0]; let box = new Box {};
}
fun receiver(item: State) => State { order = order * 10 + 1; return item; }
fun index() => i32 { order = order * 10 + 2; return 1; }
fun rhs() => i32 { order = order * 10 + 3; return 7; }
fun makeFn(item: State) => () -> i32 {
  item.count = 100; item.values[1] = 100;
  return fn[]() { return 2; };
}
fun swapBox(item: State, other: Box) => () -> i32 {
  item.box = other;
  return fn[]() { return 2; };
}
fun main() => i32 {
  let storage = new Storage {}; let item: State = storage;
  receiver(item).count = rhs();
  if order != 13 or storage.count != 7 { return 1; }
  order = 0;
  receiver(item).count += rhs();
  if order != 13 or storage.count != 14 { return 2; }
  order = 0;
  receiver(item).values[index()] += rhs();
  if order != 123 or storage.values[1] != 7 { return 3; }
  let get: () -> State = fn[item]() { return receiver(item); };
  order = 0;
  get().count += rhs();
  if order != 13 or storage.count != 21 { return 4; }
  order = 0;
  get().values[index()] = rhs();
  if order != 123 or storage.values[1] != 7 { return 5; }
  storage.count = 10; order = 0;
  get().count += makeFn(item)();
  if order != 1 or storage.count != 12 { return 6; }
  storage.values[1] = 7; order = 0;
  get().values[index()] += makeFn(item)();
  if order != 12 or storage.values[1] != 9 { return 7; }
  let original = storage.box; let other = new Box { count = 100 };
  order = 0;
  (true ? get().box : get().box).count += swapBox(item, other)();
  if order != 1 or original.count != 12 or other.count != 100 { return 8; }
  free get, original, other, storage;
  return 42;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-generic-values-and-global-methods";
      source =
        {|const base: i32 = 40;
interface I { fun value() => i32; }
class C impl I { fun value() => i32 { return base + 2; } }
fun identity<T>(value: T) => T { return value; }
fun main() => i32 {
  let item: I = new C {};
  if identity(item).value() != 42 { return 1; }
  let callback: (I) -> I = identity;
  let echoed = callback(item);
  let result = echoed.value();
  free callback, echoed;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-overridden-field-defaults";
      source =
        {|@C fun srand(seed: u32) => void;
@C fun rand() => i32;
interface I { fun echo(other: I) => I; fun value() => i32; }
class C impl I {
  let n: i32 = 0;
  fun echo(other: I) => I { return other; }
  fun value() => i32 { return n; }
}
fun make() => I { rand(); return new C { n = 20 }; }
class Holder { let item: I = make().echo(new C { n = 22 }); }
class ScalarHolder { let value: i32 = make().value(); }
fun main() => i32 {
  srand(123); let first = rand(); let second = rand(); srand(123);
  let c = new C { n = 42 };
  let holder = new Holder { item = c };
  let scalar = new ScalarHolder { value = 42 };
  if rand() != first { return 91; }
  if holder.item.value() != 42 or scalar.value != 42 { return 92; }
  srand(123); let default_holder = new Holder {};
  if rand() != second or default_holder.item.value() != 22 { return 93; }
  srand(123); let default_scalar = new ScalarHolder {};
  if rand() != second or default_scalar.value != 20 { return 94; }
  free default_holder.item;
  free c, holder, scalar, default_holder, default_scalar;
  return 42;
}
|};
      expected_exit = 42;
    };
    {
      name = "concrete-method-statements";
      source =
        {|class Box {
  let value: i32 = 0;
  fun set(first: i32, second: i32) => void { value = first + second; }
  fun add(amount: i32) => i32 { value += amount; return value; }
}
fun main() => i32 {
  let box = new Box {};
  box.set(10, 20);
  box.add(12);
  let result = box.value; free box; return result;
}
|};
      expected_exit = 42;
    };
    {
      name = "interface-while-changing-argument";
      source =
        {|interface Test { fun below(value: i32) => bool; }
class Limit impl Test {
  let maximum: i32 = 3; let checks: i32 = 0;
  fun below(value: i32) => bool { checks += 1; return value < maximum; }
}
fun main() => i32 {
  let limit = new Limit {}; let test: Test = limit; let value = 0;
  while test.below(value) {
    value += 1;
    if value > 5 { return 91; }
  }
  let valid = value == 3 and limit.checks == 4;
  free limit;
  if valid { return 42; } return 92;
}
|};
      expected_exit = 42;
    };
    {
      name = "interface-while-changing-receiver";
      source =
        {|interface Test { fun below(value: i32) => bool; }
class Limit impl Test {
  let maximum: i32 = 0; let checks: i32 = 0;
  fun below(value: i32) => bool { checks += 1; return value < maximum; }
}
fun main() => i32 {
  let yes = new Limit { maximum = 10 }; let no = new Limit {};
  let test: Test = yes; let value = 0;
  while test.below(0) {
    value += 1; test = no;
    if value > 3 { return 91; }
  }
  let valid = value == 1 and yes.checks == 1 and no.checks == 1;
  free yes, no;
  if valid { return 42; } return 92;
}
|};
      expected_exit = 42;
    };
    {
      name = "interface-while-nested-continue";
      source =
        {|interface Test { fun below(value: i32) => bool; }
class Limit impl Test {
  let maximum: i32 = 0; let checks: i32 = 0;
  fun below(value: i32) => bool { checks += 1; return value < maximum; }
}
fun main() => i32 {
  let outer_limit = new Limit { maximum = 2 };
  let inner_limit = new Limit { maximum = 3 };
  let outer_test: Test = outer_limit; let inner_test: Test = inner_limit;
  let outer = 0; let total = 0;
  while outer_test.below(outer) {
    outer += 1; let inner = 0;
    if outer > 4 { return 91; }
    while inner_test.below(inner) {
      inner += 1;
      if inner > 5 { return 92; }
      if inner == 2 { continue; }
      total += inner;
    }
    continue;
  }
  let valid = outer == 2 and total == 8 and outer_limit.checks == 3 and inner_limit.checks == 8;
  free outer_limit, inner_limit;
  if valid { return 42; } return 93;
}
|};
      expected_exit = 42;
    };
    {
      name = "while-lambda-condition-captures-current-value";
      source =
        {|fun evaluate(test: () -> bool) => bool {
  let result = test(); free test; return result;
}
fun main() => i32 {
  let value = 0;
  while evaluate(fn[value]() -> bool { return value < 3; }) {
    value += 1;
    if value > 5 { return 91; }
    continue;
  }
  if value == 3 { return 42; } return 92;
}
|};
      expected_exit = 42;
    };
    {
      name = "interface-arguments-evaluated-left-to-right";
      source =
        {|interface I { fun apply(first: i32, callback: (i32) -> i32) => i32; }
class C impl I {
  fun apply(first: i32, callback: (i32) -> i32) => i32 { return first + callback(0); }
}
class Counter { let trace: i32 = 0; }
fun mark(counter: Counter, digit: i32) => i32 {
  counter.trace = counter.trace * 10 + digit; return digit;
}
fun make_callback(counter: Counter, digit: i32) => (i32) -> i32 {
  let amount = mark(counter, digit);
  return fn[amount](value) { return amount + value; };
}
fun main() => i32 {
  let c = new C {}; let item: I = c; let counter = new Counter {};
  let first = item.apply(mark(counter, 1), make_callback(counter, 2));
  let second = item.apply(mark(counter, 3), make_callback(counter, 4));
  item.apply(mark(counter, 5), make_callback(counter, 6));
  let trace = counter.trace;
  free c, counter;
  if first == 3 and second == 7 and trace == 123456 { return 42; }
  return 1;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-method-returned-closure";
      source =
        {|interface I { fun make(offset: i32) => (i32) -> i32; }
class C impl I {
  fun make(offset: i32) => (i32) -> i32 {
    return fn[offset](value) { return offset + value; };
  }
}
fun main() => i32 {
  let c = new C {}; let item: I = c;
  let add: (i32) -> i32 = item.make(2);
  let result = add(40); free add, c; return result;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-runtime-choice";
      source =
        {|interface I { fun value() => i32; }
class C impl I { fun value() => i32 { return 20; } }
class D impl I { fun value() => i32 { return 22; } }
fun read(x: I) => i32 { return x.value(); }
fun choose(c: C, d: D, useC: bool) => I {
  let x: I = c;
  if not useC { x = d; }
  return x;
}
fun main() => i32 {
  let c = new C {}; let d = new D {};
  let result = read(choose(c, d, true)) + read(choose(c, d, false));
  free c, d; return result;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-void-dispatch-alias";
      source =
        {|interface I { fun add(amount: i32) => void; fun value() => i32; }
class C impl I {
  let n: i32 = 10;
  fun value() => i32 { return n; }
  fun add(amount: i32) => void { n += amount; }
}
fun mutate(x: I) => void { x.add(32); }
fun main() => i32 {
  let c = new C {}; let alias: I = c; mutate(alias);
  let result = c.n; free c; return result;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-field-array-return";
      source =
        {|interface I { fun value() => i32; }
class C impl I { fun value() => i32 { return 20; } }
class D impl I { fun value() => i32 { return 22; } }
class Holder { let item: I = null; }
fun make() => I { return new D {}; }
fun main() => i32 {
  let c = new C {}; let d: I = make();
  let h = new Holder { item = c };
  let items: [I; 2] = [h.item, d];
  let same: [I; 2] = items as [I; 2];
  let result = same[0].value() + same[1].value();
  free c, d, h; return result;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-multiple-implementations";
      source =
        {|interface Left { fun value() => i32; }
interface Right { fun other() => i32; }
class C impl Left, Right {
  fun value() => i32 { return 20; }
  fun other() => i32 { return 22; }
}
fun left(x: Left) => i32 { return x.value(); }
fun right(x: Right) => i32 { return x.other(); }
fun main() => i32 {
  let c = new C {}; let result = left(c) + right(c); free c; return result;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-receiver-evaluated-once";
      source =
        {|interface I { fun value() => i32; }
class C impl I { fun value() => i32 { return 40; } }
class Counter { let calls: i32 = 0; }
fun get(c: C, counter: Counter) => I { counter.calls += 1; return c; }
fun main() => i32 {
  let c = new C {}; let counter = new Counter {};
  let result = get(c, counter).value() + counter.calls * 2;
  free c, counter; return result;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-method-parameter-and-return";
      source =
        {|interface I { fun value() => i32; fun echo(other: I) => I; }
class C impl I {
  fun value() => i32 { return 20; }
  fun echo(other: I) => I { return other; }
}
class D impl I {
  fun value() => i32 { return 22; }
  fun echo(other: I) => I { return other; }
}
fun main() => i32 {
  let c = new C {}; let d = new D {}; let first: I = c;
  let second: I = first.echo(d);
  first.value();
  let result = first.value() + second.value();
  free c, d; return result;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-null-field-and-default-local";
      source =
        {|interface I { fun value() => i32; }
class C impl I { fun value() => i32 { return 42; } }
class Holder { let item: I; }
fun main() => i32 {
  let missing: I; let holder = new Holder { item = null };
  if missing != null { return 90; }
  if holder.item != null { return 91; }
  holder.item = new C {};
  let result = holder.item.value(); free holder.item, holder; return result;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-conditional-aggregate";
      source =
        {|interface I { fun value() => i32; }
class C impl I { fun value() => i32 { return 20; } }
class D impl I { fun value() => i32 { return 22; } }
fun choose(c: C, d: D, condition: bool) => I {
  let selected: I = condition ? c : d; return selected;
}
fun main() => i32 {
  let c = new C {}; let d = new D {};
  let result = choose(c, d, true).value() + choose(c, d, false).value();
  free c, d; return result;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-concrete-class-method-ABI";
      source =
        {|class Box { let n: i32 = 42; }
interface I { fun echo(item: Box) => Box; }
class C impl I { fun echo(item: Box) => Box { return item; } }
fun main() => i32 {
  let c = new C {}; let item: I = c; let box = new Box {};
  let result = item.echo(box).n;
  free c, box; return result;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-receiver-before-lambda-argument";
      source =
        {|interface I { fun apply(f: (i32) -> i32) => i32; }
class C impl I { fun apply(f: (i32) -> i32) => i32 { return f(20); } }
class Counter { let calls: i32 = 0; }
fun get(c: C, counter: Counter) => I {
  counter.calls = counter.calls * 10 + 1; return c;
}
fun mark(counter: Counter) => i32 {
  counter.calls = counter.calls * 10 + 2; return 10;
}
fun make_callback(counter: Counter) => (i32) -> i32 {
  let amount = mark(counter);
  return fn[amount](value) { return amount + value; };
}
fun main() => i32 {
  let c = new C {}; let counter = new Counter {};
  let result = get(c, counter).apply(make_callback(counter)) + counter.calls;
  free c, counter; return result;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-conversion-from-concrete-array";
      source =
        {|interface I { fun value() => i32; }
class C impl I { let n: i32; fun value() => i32 { return n; } }
fun read(item: I) => i32 { return item.value(); }
fun main() => i32 {
  let c = new C { n = 20 }; let d = new C { n = 22 };
  let concrete: [C; 2] = [c, d];
  let result = read(concrete[0]) + read(concrete[1]);
  free c, d; return result;
}|};
      expected_exit = 42;
    };
    {
      name = "interface-null-equality-and-free";
      source =
        {|interface I { fun value() => i32; }
class C impl I { fun value() => i32 { return 42; } }
fun main() => i32 {
  let empty: I = null;
  let c = new C {}; let first: I = c; let second: I = c;
  if empty != null { return 90; }
  if first == null { return 91; }
  if first != second { return 92; }
  let result = first.value(); free first; return result;
}|};
      expected_exit = 42;
    };
  ]

let tuple_fixtures =
  [
    {
      name = "tuple-globals";
      source =
        {|const point = (10, 20);
const alias = detail;
const detail: ((string, char), f32, i32) = (("shared", '\xff'), 0.25, seed + 2);
const seed = 40;
let current = alias;
let zero: ((i32, bool), f64);

fun update() { current = (("updated", 'A'), 1.0, 0); }

fun main() => i32 {
  if point[0] != 10 or point[1] != 20 { return 1; }
  if zero[0][0] != 0 or zero[0][1] or zero[1] != 0.0 { return 2; }
  if alias[0][0] != detail[0][0] or current[0][0] != detail[0][0] { return 3; }
  if detail[0][1] != 255 or detail[1] != 0.25 { return 4; }
  let saved = current;
  update();
  if current[0][1] != 'A' or saved[0][1] != 255 { return 5; }
  return saved[2];
}|};
      expected_exit = 42;
    };
    {
      name = "tuple-preludes-preserve-surrounding-expression-order";
      source =
        {|let trace = 0;
fun mark(digit: i32) => i32 { trace = trace * 10 + digit; return digit; }
fun consume(first: i32, pair: (i32, i32)) => i32 {
  return first + pair[0] + pair[1];
}
class Box {
  let value: i32 = 0;
  fun take(pair: (i32, i32)) => i32 { return pair[0] + pair[1]; }
}
fun receiver(box: Box) => Box { let ignored = mark(1); return box; }
fun arrayReceiver(values: [i32; 2]) => [i32; 2] {
  let ignored = mark(1);
  return values;
}
fun reference(box: Box, digit: i32) => Box {
  let ignored = mark(digit);
  return box;
}
fun consumeCallback(first: i32, pair: ((i32) -> i32, i32)) => i32 {
  let (callback, value) = pair;
  let result: i64 = callback(value);
  free callback;
  return first + (result as i32);
}
fun main() => i32 {
  let call = consume(mark(1), (mark(2), mark(3)));
  if trace != 123 or call != 6 { return 1; }
  trace = 0;
  let sum = mark(1) + (mark(2), mark(3))[0];
  if trace != 123 or sum != 3 { return 2; }
  trace = 0;
  let values = [mark(1), (mark(2), mark(3))[0]];
  if trace != 123 or values[0] != 1 or values[1] != 2 { return 3; }
  trace = 0;
  let box = new Box {};
  let method = receiver(box).take((mark(2), mark(3)));
  if trace != 123 or method != 5 { return 4; }
  trace = 0;
  receiver(box).value = (mark(2), mark(3))[0];
  if trace != 123 or box.value != 2 { return 5; }
  trace = 0;
  arrayReceiver(values)[mark(2) - 2] = (mark(3), mark(4))[0];
  if trace != 1234 or values[0] != 3 or values[1] != 2 { return 6; }
  trace = 0;
  let selected = arrayReceiver(values)[(mark(2), mark(3))[0] - 2];
  if trace != 123 or selected != 3 { return 7; }
  trace = 0;
  let firstObject = new Box {};
  let secondObject = new Box {};
  let thirdObject = new Box {};
  free receiver(firstObject), (reference(secondObject, 2), reference(thirdObject, 3))[0];
  if trace != 123 { return 8; }
  free thirdObject;
  trace = 0;
  let iterations = 0;
  for value in mark(1)..(mark(2), mark(3))[0] { iterations += 1; }
  if trace != 123 or iterations != 1 { return 9; }
  trace = 0;
  let closure = consumeCallback(mark(1),
    (fn[](value: i32) -> i32 { return value; }, mark(2)));
  if trace != 12 or closure != 3 { return 10; }
  free box;
  return 42;
}|};
      expected_exit = 42;
    };
    {
      name = "tuple-projected-reference-compound-assignment-evaluates-once";
      source =
        {|class Box { let value: i32 = 40; }
interface Holder { let pair: (Box, [i32; 2]); }
class Storage impl Holder { let pair: (Box, [i32; 2]); }
let calls = 0;
let holder_calls = 0;
let indices = 0;
let order = 0;
fun make(box: Box, values: [i32; 2], digit: i32) => (Box, [i32; 2]) {
  calls += 1;
  order = order * 10 + digit;
  return (box, values);
}
fun index() => i32 { indices += 1; order = order * 10 + 4; return 0; }
fun rhs(digit: i32) => i32 { order = order * 10 + digit; return 1; }
fun mutate(box: Box) => i32 { box.value = 100; order = order * 10 + 7; return 2; }
fun getHolder(holder: Holder, digit: i32) => Holder {
  holder_calls += 1;
  order = order * 10 + digit;
  return holder;
}
fun main() => i32 {
  let box = new Box {};
  let values = [20, 21];
  make(box, values, 1)[0].value += rhs(2);
  if calls != 1 or order != 12 or box.value != 41 { return 1; }
  make(box, values, 3)[1][index()] += rhs(5);
  if calls != 2 or indices != 1 or order != 12345 { return 2; }
  box.value = 40;
  order = 0;
  make(box, values, 6)[0].value += (mutate(box), 0)[0];
  if calls != 3 or order != 67 or box.value != 42 { return 3; }
  let storage = new Storage { pair = (box, values) };
  let holder: Holder = storage;
  order = 0;
  getHolder(holder, 8).pair[0].value += rhs(9);
  if holder_calls != 1 or order != 89 or box.value != 43 { return 4; }
  order = 0;
  getHolder(holder, 1).pair[1][index()] += rhs(5);
  if holder_calls != 2 or indices != 2 or order != 145 { return 5; }
  let result = values[0] + values[1] - 1;
  free storage, box;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "tuple-index-folding-bitwise-expression";
      source =
        {|fun main() => i32 {
  let pair = (20, 22);
  return pair[(~0) & 1] + pair[0];
}|};
      expected_exit = 42;
    };
    {
      name = "tuple-closure-class-default-interface-field-and-return";
      source =
        {|type Bundle = ((i32) -> i32, i32);
interface Supplies { let bundle: Bundle; fun get() => Bundle; }
class Holder impl Supplies {
  let bundle: Bundle = (fn[](value: i32) -> i32 { return value + 40; }, 2);
  fun get() => Bundle { return bundle; }
}
fun main() => i32 {
  let box = new Holder {};
  let view: Supplies = box;
  let pair = view.get();
  let direct = view.bundle;
  let callback = pair[0];
  let field_callback = direct[0];
  if field_callback(direct[1]) != 42 { return 1; }
  let result = callback(pair[1]);
  free callback, box;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "tuple-array-string-and-class-reference-elements";
      source =
        {|@C fun strcmp(left: string, right: string) => i32;
class Box { let value: i32; }
fun make() => (string, [i32; 2], Box) {
  return ("tuple", new [20, 22], new Box { value = 40 });
}
fun main() => i32 {
  let empty: (string, [i32; 2], bool);
  if strcmp(empty[0], "") != 0 or empty[1][0] != 0 or empty[2] { return 1; }
  let tuple = make();
  let copy = tuple;
  let (text, values, box) = tuple;
  if strcmp(text, "tuple") != 0 or values != copy[1] or box != copy[2] { return 2; }
  box.value += 2;
  if copy[2].value != 42 { return 3; }
  let result = values[0] + values[1];
  free values, box;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "tuple-return-patterns-and-aggregate-copy";
      source =
        {|fun make() => (i32, (i32, bool)) { return (20, (22, true)); }
fun identity(value: (i32, (i32, bool))) => (i32, (i32, bool)) { return value; }
fun main() => i32 {
  let tuple = identity(make());
  let original = tuple;
  tuple = (1, (2, false));
  const (left, (right, enabled)): (i32, (i32, bool)) = original;
  if tuple[0] != 1 or not enabled { return 1; }
  let (mutable, _) = (left, right);
  mutable += right;
  return mutable;
}|};
      expected_exit = 42;
    };
    {
      name = "tuple-evaluation-order-and-single-initializer";
      source =
        {|let count = 0;
fun next() => i32 { count += 1; return count; }
fun make() => (i32, (i32, i32)) { return (next(), (next(), next())); }
fun main() => i32 {
  let (first, (_, third)) = make();
  if count != 3 or first != 1 or third != 3 { return 1; }
  const (_, _) = (next(), next());
  if count != 5 { return 2; }
  let pair = (next(), next());
  if pair[0] != 6 or pair[1] != 7 or count != 7 { return 3; }
  let outer = 40;
  if true { let (value, extra) = (outer, 2); return value + extra; }
  return 4;
}|};
      expected_exit = 42;
    };
    {
      name = "tuple-arrays-fields-defaults-and-iteration";
      source =
        {|class Box { let point: (i32, (bool, f64)) = (0, (false, 0.0)); }
fun main() => i32 {
  let initial: (i32, (bool, f64));
  let box = new Box {};
  if initial[0] != 0 or initial[1][0] or initial[1][1] != 0.0 { return 1; }
  if box.point[0] != 0 or box.point[1][0] { return 2; }
  box.point = (20, (true, 2.0));
  let entries = [(20, 1), (20, 1)];
  entries[1] = (21, 0);
  let total = 0;
  for entry in entries { let (value, index) = entry; total += value + index; }
  if box.point[0] != 20 or not box.point[1][0] { return 3; }
  free box;
  return total;
}|};
      expected_exit = 42;
    };
    {
      name = "tuple-generics-aliases-and-nominal-arguments";
      source =
        {|type Pair = (i32, i32);
class Box<T> { let value: T; }
fun identity<T>(value: T) => T { return value; }
fun first<T,U>(value: (T,U)) => T { return value[0]; }
fun main() => i32 {
  let box = new Box<Pair> { value = identity((40, 2)) };
  let f: (Pair) -> Pair = identity;
  let pair = f(box.value);
  let result = first(pair) + pair[1];
  free f, box;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "tuple-interface-elements-and-reference-identity";
      source =
        {|interface Value { let count: i32; fun read() => i32; }
class Box impl Value { let count: i32 = 40; fun read() => i32 { return count; } }
fun wrap(box: Box) => (Value, i32) { return (box, 2); }
fun read(pair: (Value, i32)) => i32 { return pair[0].read() + pair[1]; }
fun main() => i32 {
  let box = new Box {};
  let pair: (Value, i32) = (box, 2);
  let copy = pair;
  copy[0].count = 40;
  let (view, extra) = wrap(box);
  if view != pair[0] or box.count != 40 { return 1; }
  let result = read((box, extra));
  free box;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "tuple-function-type-ambiguity-and-callback-abi";
      source =
        {|fun sum(pair: (i32, i32)) => i32 { return pair[0] + pair[1]; }
fun binary(left: i32, right: i32) => i32 { return left + right; }
fun apply(f: ((i32, i32)) -> i32, pair: (i32, i32)) => i32 { return f(pair); }
fun main() => i32 {
  let unary: ((i32, i32)) -> i32 = sum;
  let two: (i32, i32) -> i32 = binary;
  let result = apply(unary, (20, 22));
  if two(20, 22) != result { return 1; }
  free unary, two;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "tuple-closures-inside-returned-and-captured-tuples";
      source =
        {|type Callback = (i32) -> i32;
type Bundle = (Callback, (i32, bool));
fun make(offset: i32) => Bundle {
  return (fn[offset](value) { return offset + value; }, (2, true));
}
fun identity<T>(value: T) => T { return value; }
fun main() => i32 {
  let bundle = identity(make(40));
  let read: () -> i32 = fn[bundle]() {
    let (callback, (value, enabled)) = bundle;
    if enabled { return callback(value); }
    return 1;
  };
  let result = read();
  let (callback, _) = bundle;
  free callback, read;
  return result;
}|};
      expected_exit = 42;
    };
    {
      name = "tuple-closure-return-abi-through-function-values";
      source =
        {|type Bundle = ((i32) -> i32, i32);
fun make(base: i32) => Bundle { return (fn[base](x) { return base + x; }, 2); }
fun main() => i32 {
  let factory: (i32) -> Bundle = make;
  let tuple = factory(40);
  let alias = tuple;
  tuple = factory(20);
  let callback = alias[0];
  let replacement = tuple[0];
  if replacement(tuple[1]) != 22 { return 1; }
  let result = callback(alias[1]);
  free callback, replacement, factory;
  return result;
}|};
      expected_exit = 42;
    };
  ]

let optimization_source =
  "fun main() => i32 {\n\
  \  let value = 0;\n\
  \  while value < 5 { value += 1; }\n\
  \  return value + 18;\n\
   }"

let test_optimization_levels test_context =
  in_temp_dir ~prefix:"blink-optimization-" test_context (fun () ->
      Core.Out_channel.write_all "program.bl" ~data:optimization_source;
      let compile options =
        assert_success_silently "Blink compiler"
          (compiler_command ~options "program.bl");
        let ir = Core.In_channel.read_all "new_output.ll" in
        compile_and_run ~expected_exit:23;
        ir
      in
      let default_ir = compile [] in
      let o0_ir = compile [ "-O0" ] in
      assert_equal ~msg:"the default must be exactly -O0" default_ir o0_ir;
      assert_bool "-O0 should preserve stack allocations"
        (Core.String.is_substring o0_ir ~substring:"alloca");
      Core.List.iter [ "-O1"; "-O2"; "-O3" ] ~f:(fun level ->
          let ir = compile [ level ] in
          assert_bool
            (Printf.sprintf "%s should run the standard optimizing pipeline"
               level)
            (not (Core.String.is_substring ir ~substring:"alloca"))))

let test_conflicting_optimization_levels test_context =
  in_temp_dir ~prefix:"blink-optimization-error-" test_context (fun () ->
      Core.Out_channel.write_all "program.bl" ~data:optimization_source;
      let command =
        compiler_command ~options:[ "-O1"; "-O2" ] "program.bl"
        ^ " > command.stdout 2> command.stderr"
      in
      match Core_unix.system command with
      | Error (`Exit_non_zero _) -> ()
      | status ->
          assert_failure
            (Printf.sprintf
               "conflicting optimization levels should fail, got: %s"
               (Core_unix.Exit_or_signal.to_string_hum status)))

let test_inline_function =
  let source =
    "inline fun add_two(value: i32) => i32 {\n\
    \  let result = value + 2;\n\
    \  return result;\n\
     }\n\
     fun main() => i32 { return add_two(40); }"
  in
  let check_ir ir =
    assert_bool "the O0 always-inliner should remove the call"
      (not (Core.String.is_substring ir ~substring:"call i32 @add_two"));
    assert_bool "the fully inlined internal function should be removed"
      (not
         (Core.String.is_substring ir ~substring:"define internal i32 @add_two"))
  in
  test_fixture ~check_ir { name = "inline"; source; expected_exit = 42 }

let native_fixtures fixtures =
  List.concat_map
    (fun fixture ->
      at_both_levels fixture.name (fun optimization ->
          test_fixture ~optimization fixture))
    fixtures

let suite =
  let executable_tests =
    List.map (fun fixture -> fixture.name >:: test_fixture fixture) fixtures
  in
  "Compiler end-to-end"
  >::: [
         "optimization levels"
         >::: [
                "compile and execute" >:: test_optimization_levels;
                "reject conflicting flags"
                >:: test_conflicting_optimization_levels;
              ];
         "inline function" >:: test_inline_function;
         "unique drop order"
         >:: test_drop_order unique_fixture "2 1 9 3 4 5 6 7 8 5 ";
         "unique transfer drop order"
         >:: test_drop_order transfer_fixture
               "22 20 20 22 3 5 7 70 9 90 11 10 12 ";
         "unique optimized transfers"
         >:: test_fixture ~optimization:"-O2" transfer_fixture;
         "unique optimized" >:: test_fixture ~optimization:"-O2" unique_fixture;
         "unique replacement drop order"
         >:: test_drop_order reassignment_fixture
               ("1 2 3 2 1 3 " (* both sides of the branch *)
              ^ "4 7 8 9 4 5 6 7 8 9 " (* zero and two range iterations *)
              ^ "17 18 19 20 22 ");
         "unique optimized reassignment"
         >:: test_fixture ~optimization:"-O2" reassignment_fixture;
         "owned aggregates" >:: test_fixture aggregate_fixture;
         "optimized owned aggregates"
         >:: test_fixture ~optimization:"-O2" aggregate_fixture;
         "destructors run before field and storage cleanup"
         >:: test_drop_order destructor_fixture "9 11 14 4 15 3 ";
         "optimized destructors"
         >:: test_fixture ~optimization:"-O2" destructor_fixture;
         "owned fields recursive drop order"
         >:: test_drop_order owned_fields_fixture
               ("3 2 1 0 3 2 1 " (* conditional transfer or guarded cleanup *)
              ^ "3 2 1 " (* discarded result *)
              ^ "7 6 5 12 11 " (* branch and nested field replacements *)
              ^ "13 21 10 4 ");
         (* return from consume *)
         "optimized owned fields"
         >:: test_fixture ~optimization:"-O2" owned_fields_fixture;
         "unique array allocation and drop order"
         >:: test_drop_order
               ~check_ir:(fun ir ->
                 Test_support.assert_contains
                   ~substring:"call ptr @malloc(i64 8)" ir;
                 assert_bool "owner moves must not copy an array"
                   (not (Core.String.is_substring ir ~substring:"@llvm.memcpy")))
               unique_array_fixture "1 2 3 2 1 3 4 6 20 5 ";
         "unique optimized arrays"
         >:: test_fixture ~optimization:"-O2" unique_array_fixture;
         "borrowed array is freed once by the owner"
         >:: test_drop_order borrowed_array_fixture "21 ";
         "optimized borrowed array"
         >:: test_fixture ~optimization:"-O2" borrowed_array_fixture;
         "moved array diagnostic under check-only"
         >:: test_rejection ~options:[ "-check-only" ]
               ~expected:
                 [
                   "program.bl:3:12";
                   "Use of moved owner a";
                   "program.bl[2.13-2.19]";
                 ]
               {|fun bad(a: Unique<[i32; 2]>) => i32 {
    let b = move a;
    return a[0];
}|};
         "unique loop drop order"
         >:: test_drop_order loop_ownership_fixture
               ("4 5 6 7 8 " (* mixed continue and fallthrough *)
              ^ "1 3 2 " (* start and step once, upper bound twice *)
              ^ "1 2 3 2 1 3 " (* break and zero iterations *)
              ^ "10 11 10 11 12 " (* consuming tests with both exits *) ^ "42 "
               );
         "unique optimized loops"
         >:: test_fixture ~optimization:"-O2" loop_ownership_fixture;
         "loop use after continue under check-only"
         >:: test_rejection ~options:[ "-check-only" ]
               ~expected:
                 [
                   "program.bl:4:9";
                   "Use of possibly moved owner a";
                   "program.bl[5.10-5.16]";
                 ]
               {|class User { let age = 20; }
fun take(x: Unique<User>) {}
fun f(a: Unique<User>) {
  while a.age > 0 {
    take(move a);
    continue;
  }
}|};
         "self-move diagnostic under check-only"
         >:: test_rejection ~options:[ "-check-only" ]
               ~expected:[ "program.bl:3:7"; "Cannot move owner a into itself" ]
               "class User {}\nfun f(a: Unique<User>) {\n  a = move a;\n}";
         "move diagnostic under check-only" >:: test_move_diagnostic;
         "unique native execution" >::: native_fixtures unique_fixtures;
         "heap array escapes function" >:: test_heap_array;
         "calls require all arguments"
         >::: List.map test_underapplication
                (* The typing suite owns the arity matrix. These cases
                   check CLI diagnostics and that failure prevents IR emission. *)
                [ "named-value-zero-expression"; "named-void-zero-statement" ];
         "interface runtime dispatch"
         >::: native_fixtures (interface_fixtures @ generic_interface_fixtures);
         "generic native execution" >::: native_fixtures generic_fixtures;
         "tuple native execution" >::: native_fixtures tuple_fixtures;
         "character native execution"
         >::: at_both_levels "" (fun optimization ->
             test_fixture ~optimization char_fixture);
         "native execution" >::: executable_tests;
       ]

let () = run_test_tt_main suite
