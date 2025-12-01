# pychan

[![Build Status](https://github.com/kmizu/pychan/actions/workflows/ci.yml/badge.svg)](https://github.com/kmizu/pychan/actions/workflows/ci.yml)

Scala 3 implementation of a tiny, statically-typed language that transpiles to Python. Supported types: integers, booleans, strings (with interpolation), lists, dictionaries, and records (field containers without methods). Operators include arithmetic (`+ - * / %`), logical (`and`, `or`, `not`), comparisons, and `+` for concatenation of strings and lists.

## Syntax at a Glance
- Variables: `val name = expr;` for immutable bindings, `var name = expr;` for mutable bindings, `name = expr;` for reassignment of `var`.
- Control: `if (cond) { ... } else { ... }`, `while (cond) { ... }`, `for (item in expr) { ... }`.
- Functions: `fn name(a, b) { return a + b; }`; use `return;` or `return expr;`.
- Types: optional annotations on bindings and params/returns (e.g., `val x: int = 1;`, `fn add(a: int, b: int): int { ... }`).
- Literals: lists `[1, 2]`, dictionaries `dict { "key": value }`, records `record { field: value }`.
- Access: `record.field` becomes subscripting in Python; indexing uses `target[expr]`.
- Typing rules: `+` works on `int+int`, `string+string`, or `list+list`; relational operators expect operands of the same ordered type; `if`/`while` conditions must be boolean; `val` bindings cannot be reassigned.
- Built-ins: `len(value)`, `range(int|int,int,int)`, `print(value)`, `int/str/bool`, `list()`, `sum(list[int])`.
- String interpolation: `"hi ${name}"` becomes Python `f"hi {name}"`.
- Imports: `import mod;`, `import mod.sub as alias;`, `from pkg.mod import name, other as alias;` map directly to Python imports.
- Semicolons are optional; newlines or block boundaries are enough to separate statements.
- Dataclasses: `dataclass Person(name: string, age: int) { ... }` becomes Python `@dataclass class Person` with `__getitem__` for field lookup; construct via `Person("Ann", 20)`; methods inside `{}` are emitted as class methods.

## Build & Run
1. Install a JVM (Java 17+) and sbt.
2. Transpile a file to Python:
   - `sbt "run examples/sample.pychan"` prints Python to stdout.
   - `cat examples/sample.pychan | sbt "run"` reads from stdin.
3. Run the Scala test suite: `sbt test`.

## Example
pychan:
```plain
fn shout(name) {
  return "Hello, ${name}!"
}

val person = record { name: "Mori", age: 29 }
val scores = dict { "math": 80, "eng": 75 }

if (scores["math"] > 70 and scores["eng"] > 70) {
  val status = "ok"
} else {
  val status = "needs work"
}

val greeting = shout(person.name)
```

Emitted Python:
```python
def shout(name):
    return f"Hello, {name}!"
person = {"name": "Mori", "age": 29}
scores = {"math": 80, "eng": 75}
if (scores["math"] > 70 and scores["eng"] > 70):
    status = "ok"
else:
    status = "needs work"
greeting = shout(person["name"])
```

Use the generated Python with standard tooling (e.g., pipe into `python3` or save to a file). A minimal static checker rejects mismatched operations (e.g., indexing non-collections, mutating `val`s) and checks function bodies/returns. Keep scripts focused on expressions, data shaping, control flow, and lightweight helpers.

## Sample Programs
- `examples/sample.pychan`: Basic records, loops, and conditionals.
- `examples/fizzbuzz.pychan`: FizzBuzz over a range with list building.
- `examples/functions_and_annotations.pychan`: Typed functions, list mapping, and string interpolation.
- `examples/records_and_imports.pychan`: Records plus `json` import for serialization.
- `examples/sum_and_print.pychan`: Simple aggregation and printing.
- `examples/range_filter.pychan`: Filtering numbers with conditionals.
- `examples/nested_records.pychan`: Nested record construction and access.
- `examples/boolean_logic.pychan`: Complex boolean conditions and loops.
- `examples/dict_updates.pychan`: Dictionary construction and updates.
- `examples/list_concat.pychan`: List concatenation and length usage.
- `examples/dataclass_person.pychan`: Dataclass definition and constructor usage.
