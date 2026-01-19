package nostradamus

// test the JITInterpreter
object Main extends App:
    val pred = Not(And(Lt(Num(50)), Gt(Num(10))))

    JITInterpreter.evalPred(pred)(Cons(Num(42), Num(15))) match
        case Right(result) => println(s"Result: $result")
        case Left(error)   => println(s"Error: $error")
