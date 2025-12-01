# pychan

[![Build Status](https://github.com/kmizu/pychan/actions/workflows/ci.yml/badge.svg)](https://github.com/kmizu/pychan/actions/workflows/ci.yml)

Scala 3 implementation of a tiny, statically-typed language that transpiles to Python. It aims to stay close to Python’s runtime behavior while providing lightweight static checks (types, mutability, and safe access).

## Syntax at a Glance
- Variables: `val name = expr` (immutable), `var name = expr` (mutable), `name = expr` (reassign `var`).
- Control: `if (cond) { ... } else { ... }`, `while (cond) { ... }`, `for (item in expr) { ... }`.
- Functions: `fn name(a, b) { return a + b }`; optional return/param types.
- Types: optional annotations on bindings and params/returns (`int`, `string`, `bool`, `none`, `list[T]`, `dict[K,V]`, `record { ... }`, or named `dataclass`).
- Data: lists `[1, 2]`, dictionaries `dict { "key": value }`, records `record { field: value }`, dataclasses `dataclass Person(name: string, age: int) { ... }`.
- Access: `record.field` becomes subscripting in Python; indexing uses `target[expr]`.
- Typing rules: `+` supports `int+int`, `string+string`, `list+list`; comparisons expect ordered/compatible types; `if`/`while` conditions must be boolean; `val` cannot be reassigned.
- Built-ins: `len(value)`, `range(int|int,int,int)`, `print(value)`, `int/str/bool`, `list()`, `sum(list[int])`.
- String interpolation: `"hi ${name}"` → Python `f"hi {name}"`.
- Imports: `import mod`, `import mod.sub as alias`, `from pkg.mod import name, other as alias`.
- Semicolons are optional; newlines or block boundaries separate statements.

## Build & Run
1) Install a JVM (Java 17+) and sbt.  
2) Transpile a file to Python:  
   - `sbt "run examples/sample.pychan"` prints Python to stdout.  
   - `cat examples/sample.pychan | sbt "run"` reads from stdin.  
3) Run tests: `sbt test` (Python execution is also smoke-tested from transpiled output).

## Example
pychan:
```plain
dataclass Person(name: string, age: int) { }

fn shout(name: string): string {
  return "Hello, ${name}!"
}

val person = Person("Mori", 29)
val scores = dict { "math": 80, "eng": 75 }

if (scores["math"] > 70 and scores["eng"] > 70) {
  val status = "ok"
} else {
  val status = "needs work"
}

val greeting = shout(person["name"])
```

Emitted Python:
```python
from dataclasses import dataclass
@dataclass
class Person:
    name: str
    age: int
    def __getitem__(self, key):
        return getattr(self, key)

def shout(name):
    return f"Hello, {name}!"
person = Person("Mori", 29)
scores = {"math": 80, "eng": 75}
if (scores["math"] > 70 and scores["eng"] > 70):
    status = "ok"
else:
    status = "needs work"
greeting = shout(person["name"])
```

Use the generated Python with standard tooling (e.g., pipe into `python3` or save to a file). The static checker enforces types, dataclass constructors, mutability rules, and safe access; keep scripts focused on expressions, data shaping, control flow, and lightweight helpers.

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
