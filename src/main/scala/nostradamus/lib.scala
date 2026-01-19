package nostradamus

import scala.util.control.NoStackTrace

sealed trait Value

sealed trait Bool extends Value

object Bool:

    def lift(b: Boolean): Bool = if b then True else False

    def and(a: Bool, b: Bool): Bool = (a, b) match
        case (True, True)   => True
        case (True, False)  => False
        case (False, True)  => False
        case (False, False) => False

    def or(a: Bool, b: Bool): Bool = (a, b) match
        case (True, True)   => True
        case (True, False)  => True
        case (False, True)  => True
        case (False, False) => False

    def not(a: Bool): Bool = a match
        case True  => False
        case False => True

case object True  extends Bool
case object False extends Bool

case class Num(n: Int)    extends Value
case class Str(s: String) extends Value

case class Cons(left: Value, right: Value) extends Value

case class Arg(value: () => Value) extends Value

sealed trait Predicate

case class Eq(value: Value) extends Predicate
case class Lt(value: Num)   extends Predicate
case class Gt(value: Num)   extends Predicate

case class AtLeft(pred: Predicate)  extends Predicate
case class AtRight(pred: Predicate) extends Predicate

case class And(left: Predicate, right: Predicate) extends Predicate
case class Or(left: Predicate, right: Predicate)  extends Predicate
case class Not(pred: Predicate)                   extends Predicate

case class TypeError(msg: String) extends Exception(msg), NoStackTrace

trait Interpreter:
    def evalPred(pred: Predicate): Value => Either[String, Bool]
