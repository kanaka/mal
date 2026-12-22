import operator
import sys
import traceback

import mal_readline
import mal_types as types
import printer
import reader

# read
READ = reader.read_str


# eval
def eval_(ast, env):
    # This fake loop reduces the diff with later steps.
    while True:

        # print('EVAL: ' + printer.pr_str(ast))

        if types.symbol_q(ast):
            if ast in env:
                return env[ast]
            raise KeyError("'" + ast + "' not found")
        if types.vector_q(ast):
            return types.Vector(eval_(a, env) for a in ast)
        if types.hash_map_q(ast):
            return types.HashMap((k, eval_(v, env)) for k, v in ast.items())
        if not types.list_q(ast) or not ast:
            return ast  # primitive value, return unchanged

        # apply list
        return apply_(ast, env)


def apply_(ast, env):
    a0 = ast[0]
    f = eval_(a0, env)
    if types.function_q(f):
        args = ast[1:]
        return f(*(eval_(a, env) for a in args))
    raise TypeError("Can only apply functions")


# print
PRINT = printer.pr_str

# repl
repl_env = {}


def rep(str_):
    return PRINT(eval_(READ(str_), repl_env))


repl_env["+"] = operator.add
repl_env["-"] = operator.sub
repl_env["*"] = operator.mul
repl_env["/"] = operator.floordiv

# repl loop
while True:
    try:
        line = mal_readline.readline("user> ")
        print(rep(line))
    except EOFError:
        print()
        break
    except reader.Blank:
        continue
    # pylint: disable-next=broad-exception-caught
    except Exception:
        print("".join(traceback.format_exception(*sys.exc_info())))
