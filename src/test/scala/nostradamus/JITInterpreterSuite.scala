package nostradamus

class JITInterpreterSuite extends InterpreterSuite:
    def interpreter: Interpreter = JITInterpreter
