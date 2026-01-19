package nostradamus

import scala.quoted.*
import scala.quoted.staging.*
import scala.compiletime.*

object JITInterpreter extends Interpreter:

    given Compiler = Compiler.make(this.getClass.getClassLoader)

    object macros:
        def evalPred(pred: Predicate)(using Quotes): Expr[Value => Either[String, Bool]] =
            import quotes.reflect.*
            pred match
                case Eq(value)    => '{ (v: Value) => Right(Bool.lift(v == value)) }
                case Lt(const)    =>
                    '{ (v: Value) =>
                        v match
                            case Num(lhs) => Right(Bool.lift(lhs < const.n))
                            case err      => Left(s"Type error in Lt: expected Num, got $err")
                    }
                case Gt(const)    =>
                    '{ (v: Value) =>
                        v match
                            case Num(lhs) => Right(Bool.lift(lhs > const.n))
                            case err      => Left(s"Type error in Gt: expected Num, got $err")
                    }
                case AtLeft(pred) =>
                    val pcode = evalPred(pred)
                    '{ (v: Value) =>
                        v match
                            case cons: Cons => ${ Expr.betaReduce('{ $pcode(cons.left) }) }
                            case err        => Left(s"Type error in AtLeft: expected Cons, got $err")
                    }

                case AtRight(pred) =>
                    val pcode = evalPred(pred)
                    '{ (v: Value) =>
                        v match
                            case cons: Cons => ${ Expr.betaReduce('{ $pcode(cons.right) }) }
                            case err        => Left(s"Type error in AtRight: expected Cons, got $err")
                    }

                case And(left, right) =>
                    val lcode = evalPred(left)
                    val rcode = evalPred(right)
                    '{ (v: Value) =>
                        for
                            l <- ${ Expr.betaReduce('{ $lcode(v) }) }
                            r <- ${ Expr.betaReduce('{ $rcode(v) }) }
                        yield Bool.and(l, r)
                    }
                case Or(left, right)  =>
                    val lcode = evalPred(left)
                    val rcode = evalPred(right)
                    '{ (v: Value) =>
                        for
                            l <- ${ Expr.betaReduce('{ $lcode(v) }) }
                            r <- ${ Expr.betaReduce('{ $rcode(v) }) }
                        yield Bool.or(l, r)
                    }
                case Not(pred)        =>
                    val pcode = evalPred(pred)
                    '{ (v: Value) =>
                        ${ Expr.betaReduce('{ $pcode(v) }) }.map(Bool.not)
                    }
                case _                => '{ (v: Value) => Right(True) }

    def evalPred(pred: Predicate): Value => Either[String, Bool] =
        run:
            import quotes.reflect.*
            val code = macros.evalPred(pred)
            println(code.asTerm.show)
            code
