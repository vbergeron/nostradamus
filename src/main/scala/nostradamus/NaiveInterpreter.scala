package nostradamus

import scala.util.boundary

object NaiveInterpreter extends Interpreter:
    def evalPred(pred: Predicate): Value => Either[String, Bool] =
        pred match
            case Eq(const) => (v: Value) => Right(Bool.lift(v == const))
            case Lt(const) => {
                case Num(lhs) => Right(Bool.lift(lhs < const.n))
                case err      => Left(s"Type error in Lt: expected Num, got $err")
            }
            case Gt(const) => {
                case Num(lhs) => Right(Bool.lift(lhs > const.n))
                case err      => Left(s"Type error in Gt: expected Num, got $err")
            }

            case AtLeft(pred) =>
                val p = evalPred(pred)
                {
                    case cons: Cons => p.apply(cons.left)
                    case err        => Left(s"Type error in AtLeft: expected Cons, got $err")
                }

            case AtRight(pred) =>
                val p = evalPred(pred)
                {
                    case cons: Cons => p.apply(cons.right)
                    case err        => Left(s"Type error in AtRight: expected Cons, got $err")
                }

            case And(left, right) =>
                val lp = evalPred(left)
                val rp = evalPred(right)
                v =>
                    for
                        l <- lp.apply(v)
                        r <- rp.apply(v)
                    yield Bool.and(l, r)

            case Or(left, right) =>
                val lp = evalPred(left)
                val rp = evalPred(right)
                v =>
                    for
                        l <- lp.apply(v)
                        r <- rp.apply(v)
                    yield Bool.or(l, r)

            case Not(pred) =>
                val p = evalPred(pred)
                v => p.apply(v).map(Bool.not)
