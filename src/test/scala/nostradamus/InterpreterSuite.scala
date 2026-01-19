package nostradamus

abstract class InterpreterSuite extends munit.FunSuite:

    def interpreter: Interpreter

    // ==================== Eq tests ====================

    test("Eq matches equal Num values"):
        val pred = Eq(Num(42))
        assertEquals(interpreter.evalPred(pred)(Num(42)), Right(True))

    test("Eq does not match different Num values"):
        val pred = Eq(Num(42))
        assertEquals(interpreter.evalPred(pred)(Num(99)), Right(False))

    test("Eq matches equal Str values"):
        val pred = Eq(Str("hello"))
        assertEquals(interpreter.evalPred(pred)(Str("hello")), Right(True))

    test("Eq does not match different Str values"):
        val pred = Eq(Str("hello"))
        assertEquals(interpreter.evalPred(pred)(Str("world")), Right(False))

    test("Eq does not match different types"):
        val pred = Eq(Num(42))
        assertEquals(interpreter.evalPred(pred)(Str("42")), Right(False))

    // ==================== Lt tests ====================

    test("Lt returns True when value is less than constant"):
        val pred = Lt(Num(10))
        assertEquals(interpreter.evalPred(pred)(Num(5)), Right(True))

    test("Lt returns False when value is equal to constant"):
        val pred = Lt(Num(10))
        assertEquals(interpreter.evalPred(pred)(Num(10)), Right(False))

    test("Lt returns False when value is greater than constant"):
        val pred = Lt(Num(10))
        assertEquals(interpreter.evalPred(pred)(Num(15)), Right(False))

    test("Lt returns type error for non-Num value"):
        val pred = Lt(Num(10))
        val result = interpreter.evalPred(pred)(Str("hello"))
        assert(result.isLeft)

    // ==================== Gt tests ====================

    test("Gt returns True when value is greater than constant"):
        val pred = Gt(Num(10))
        assertEquals(interpreter.evalPred(pred)(Num(15)), Right(True))

    test("Gt returns False when value is equal to constant"):
        val pred = Gt(Num(10))
        assertEquals(interpreter.evalPred(pred)(Num(10)), Right(False))

    test("Gt returns False when value is less than constant"):
        val pred = Gt(Num(10))
        assertEquals(interpreter.evalPred(pred)(Num(5)), Right(False))

    test("Gt returns type error for non-Num value"):
        val pred = Gt(Num(10))
        val result = interpreter.evalPred(pred)(Str("hello"))
        assert(result.isLeft)

    // ==================== AtLeft tests ====================

    test("AtLeft evaluates predicate on left element of Cons"):
        val pred = AtLeft(Eq(Num(1)))
        val value = Cons(Num(1), Num(2))
        assertEquals(interpreter.evalPred(pred)(value), Right(True))

    test("AtLeft returns False when left element does not match"):
        val pred = AtLeft(Eq(Num(99)))
        val value = Cons(Num(1), Num(2))
        assertEquals(interpreter.evalPred(pred)(value), Right(False))

    test("AtLeft returns type error for non-Cons value"):
        val pred = AtLeft(Eq(Num(1)))
        val result = interpreter.evalPred(pred)(Num(1))
        assert(result.isLeft)

    // ==================== AtRight tests ====================

    test("AtRight evaluates predicate on right element of Cons"):
        val pred = AtRight(Eq(Num(2)))
        val value = Cons(Num(1), Num(2))
        assertEquals(interpreter.evalPred(pred)(value), Right(True))

    test("AtRight returns False when right element does not match"):
        val pred = AtRight(Eq(Num(99)))
        val value = Cons(Num(1), Num(2))
        assertEquals(interpreter.evalPred(pred)(value), Right(False))

    test("AtRight returns type error for non-Cons value"):
        val pred = AtRight(Eq(Num(2)))
        val result = interpreter.evalPred(pred)(Str("test"))
        assert(result.isLeft)

    // ==================== And tests ====================

    test("And returns True when both predicates are true"):
        val pred = And(Gt(Num(5)), Lt(Num(15)))
        assertEquals(interpreter.evalPred(pred)(Num(10)), Right(True))

    test("And returns False when left predicate is false"):
        val pred = And(Gt(Num(15)), Lt(Num(20)))
        assertEquals(interpreter.evalPred(pred)(Num(10)), Right(False))

    test("And returns False when right predicate is false"):
        val pred = And(Gt(Num(5)), Lt(Num(8)))
        assertEquals(interpreter.evalPred(pred)(Num(10)), Right(False))

    test("And returns False when both predicates are false"):
        val pred = And(Gt(Num(20)), Lt(Num(5)))
        assertEquals(interpreter.evalPred(pred)(Num(10)), Right(False))

    test("And propagates type errors"):
        val pred = And(Lt(Num(10)), Gt(Num(5)))
        val result = interpreter.evalPred(pred)(Str("test"))
        assert(result.isLeft)

    // ==================== Or tests ====================

    test("Or returns True when both predicates are true"):
        val pred = Or(Gt(Num(5)), Lt(Num(15)))
        assertEquals(interpreter.evalPred(pred)(Num(10)), Right(True))

    test("Or returns True when only left predicate is true"):
        val pred = Or(Gt(Num(5)), Lt(Num(8)))
        assertEquals(interpreter.evalPred(pred)(Num(10)), Right(True))

    test("Or returns True when only right predicate is true"):
        val pred = Or(Gt(Num(15)), Lt(Num(20)))
        assertEquals(interpreter.evalPred(pred)(Num(10)), Right(True))

    test("Or returns False when both predicates are false"):
        val pred = Or(Gt(Num(20)), Lt(Num(5)))
        assertEquals(interpreter.evalPred(pred)(Num(10)), Right(False))

    test("Or propagates type errors"):
        val pred = Or(Lt(Num(10)), Gt(Num(5)))
        val result = interpreter.evalPred(pred)(Str("test"))
        assert(result.isLeft)

    // ==================== Not tests ====================

    test("Not negates True to False"):
        val pred = Not(Eq(Num(42)))
        assertEquals(interpreter.evalPred(pred)(Num(99)), Right(True))

    test("Not negates False to True"):
        val pred = Not(Eq(Num(42)))
        assertEquals(interpreter.evalPred(pred)(Num(42)), Right(False))

    test("Not propagates type errors"):
        val pred = Not(Lt(Num(10)))
        val result = interpreter.evalPred(pred)(Str("test"))
        assert(result.isLeft)

    // ==================== Nested predicate tests ====================

    test("deeply nested AtLeft/AtRight navigation"):
        val nested = Cons(Cons(Num(1), Num(2)), Cons(Num(3), Num(4)))
        val pred = AtLeft(AtRight(Eq(Num(2))))
        assertEquals(interpreter.evalPred(pred)(nested), Right(True))

    test("complex predicate combining And, Or, Not"):
        // (x > 5 AND x < 15) OR (x == 100)
        val pred = Or(And(Gt(Num(5)), Lt(Num(15))), Eq(Num(100)))
        assertEquals(interpreter.evalPred(pred)(Num(10)), Right(True))
        assertEquals(interpreter.evalPred(pred)(Num(100)), Right(True))
        assertEquals(interpreter.evalPred(pred)(Num(50)), Right(False))
