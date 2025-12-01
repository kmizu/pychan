package pychan

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.util.concurrent.TimeUnit

class TranspilerSpec extends munit.FunSuite:

  test("transpiles sample program to Python") {
    val source =
      """val person = record { name: "Mori", age: 29 };
        |val scores = dict { "math": 80, "eng": 75 };
        |
        |if (scores["math"] > 70 and scores["eng"] > 70) {
        |  val status = "ok";
        |} else {
        |  val status = "needs work";
        |}
        |
        |val greeting = "Hello, " + person.name;
        |""".stripMargin

    val expected =
      """person = {"name": "Mori", "age": 29}
        |scores = {"math": 80, "eng": 75}
        |if (scores["math"] > 70 and scores["eng"] > 70):
        |    status = "ok"
        |else:
        |    status = "needs work"
        |greeting = "Hello, " + person["name"]
        |""".stripMargin.trim

    val result = Transpiler.transpile(source).fold(fail(_), identity)
    assertEquals(result.trim, expected)
  }

  test("rejects reassignment to immutable val") {
    val source =
      """val x = 1;
        |x = 2;
        |""".stripMargin

    Transpiler.transpile(source) match
      case Left(err) => assert(err.contains("immutable val"))
      case Right(_)  => fail("Expected a type error for immutable assignment")
  }

  test("rejects mixing incompatible types in addition") {
    val source =
      """val n = 1;
        |val s = "hi";
        |var out = n + s;
        |""".stripMargin

    Transpiler.transpile(source) match
      case Left(err) => assert(err.contains("Operator '+'"))
      case Right(_)  => fail("Expected a type error for mixed '+'")
  }

  test("annotated empty list assigns to list[int]") {
    val source =
      """var evens: list[int] = []
        |for (n in range(4)) {
        |  evens = evens + [n]
        |}
        |""".stripMargin

    val result = Transpiler.transpile(source).fold(fail(_), identity)
    assert(result.contains("evens = evens + [n]"))
  }

  test("builtins: sum/range/list/dict/int/str/bool") {
    val source =
      """val xs = range(3);
        |val total = sum(xs);
        |val emptyList = list();
        |val emptyDict = dict {};
        |val s = str(1);
        |val b = bool(1);
        |val i = int("2");
        |""".stripMargin

    val expected =
      """xs = range(3)
        |total = sum(xs)
        |emptyList = list()
        |emptyDict = {}
        |s = str(1)
        |b = bool(1)
        |i = int("2")
        |""".stripMargin.trim

    val result = Transpiler.transpile(source).fold(fail(_), identity)
    assertEquals(result.trim, expected)
  }

  test("semicolons are optional") {
    val source =
      """val x = 1
        |val y = x + 2
        |fn add(a, b) { return a + b }
        |val z = add(x, y)
        |""".stripMargin

    val expected =
      """x = 1
        |y = x + 2
        |def add(a, b):
        |    return a + b
        |z = add(x, y)
        |""".stripMargin.trim

    val result = Transpiler.transpile(source).fold(fail(_), identity)
    assertEquals(result.trim, expected)
  }

  test("sum rejects non-int lists") {
    val source =
      """val xs = ["a"];
        |val total = sum(xs);
        |""".stripMargin

    Transpiler.transpile(source) match
      case Left(err) => assert(err.contains("sum expects list[int]"))
      case Right(_)  => fail("Expected type error for sum over non-int list")
  }

  test("type annotations are enforced on bindings and returns") {
    val badVal =
      """val x: int = "hi";
        |""".stripMargin
    Transpiler.transpile(badVal) match
      case Left(err) => assert(err.contains("Binding 'x' type mismatch"))
      case Right(_)  => fail("Expected type error for annotated val")

    val badReturn =
      """fn foo(): int {
        |  return "nope";
        |}
        |""".stripMargin
    Transpiler.transpile(badReturn) match
      case Left(err) => assert(err.contains("Return of 'foo' type mismatch"))
      case Right(_)  => fail("Expected type error for return annotation")

    val good =
      """fn inc(a: int): int { return a + 1; }
        |val y: int = inc(1);
        |""".stripMargin
    val expected =
      """def inc(a):
        |    return a + 1
        |y = inc(1)
        |""".stripMargin.trim
    val ok = Transpiler.transpile(good).fold(fail(_), identity)
    assertEquals(ok.trim, expected)
  }

  test("supports functions and range/len builtins") {
    val source =
      """fn add(a, b) {
        |  return a + b;
        |}
        |
        |val nums = range(3);
        |var out = [];
        |for (n in nums) {
        |  out = out + [add(n, 1)];
        |}
        |val count = len(out);
        |""".stripMargin

    val expected =
      """def add(a, b):
        |    return a + b
        |nums = range(3)
        |out = []
        |for n in nums:
        |    out = out + [add(n, 1)]
        |count = len(out)
        |""".stripMargin.trim

    val result = Transpiler.transpile(source).fold(fail(_), identity)
    assertEquals(result.trim, expected)
  }

  test("imports and from-imports") {
    val source =
      """import math;
        |import json as js;
        |from utils.helpers import greet, shout as yell;
        |""".stripMargin

    val expected =
      """import math
        |import json as js
        |from utils.helpers import greet, shout as yell
        |""".stripMargin.trim

    val result = Transpiler.transpile(source).fold(fail(_), identity)
    assertEquals(result.trim, expected)
  }

  test("renders string interpolation as f-strings") {
    val source =
      """val name = "Ann";
        |val msg = "hi ${name}";
        |""".stripMargin

    val expected =
      """name = "Ann"
        |msg = f"hi {name}"
        |""".stripMargin.trim

    val result = Transpiler.transpile(source).fold(fail(_), identity)
    assertEquals(result.trim, expected)
  }

  test("transpiled code runs correctly with python") {
    val source =
      """dataclass Person(name: string, age: int) { }
        |val xs = [1, 2, 3]
        |val total = sum(xs)
        |val ann = Person("Ann", 20)
        |print(total)
        |print(ann["name"])
        |""".stripMargin

    val python = Transpiler.transpile(source).fold(fail(_), identity)
    val output = runPython(python)
    assertEquals(output.trim, "6\nAnn")
  }

  private def runPython(code: String): String =
    val tmp = Files.createTempFile("pychan-run", ".py")
    Files.writeString(tmp, code, StandardCharsets.UTF_8)
    val pb = new ProcessBuilder("python3", tmp.toString)
    pb.redirectErrorStream(true)
    val proc = pb.start()
    if !proc.waitFor(10, TimeUnit.SECONDS) then
      proc.destroyForcibly()
      fail("python3 execution timed out")
    val out = new String(proc.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    tmp.toFile.delete()
    out
