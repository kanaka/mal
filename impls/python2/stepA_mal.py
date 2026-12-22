# pylint: disable=invalid-name
# Disabled because the file name contains a capital letter.  Ideally,
# we would check the rest of the module, but this does not matter much
# as step9 is almost identical.

import functools
import sys
import traceback

import core
import mal_readline
import mal_types as types
import printer
import reader
from env import Env

# read
READ = reader.read_str


# eval
def qq_loop(acc, elt):
    if (
        types.list_q(elt)
        and len(elt) == 2
        and types.symbol_q(elt[0])
        and elt[0] == "splice-unquote"
    ):
        return types.list_(types.Symbol("concat"), elt[1], acc)
    return types.list_(types.Symbol("cons"), quasiquote(elt), acc)


def qq_foldr(seq):
    return functools.reduce(qq_loop, reversed(seq), types.list_())


def quasiquote(ast):
    if types.list_q(ast):
        if len(ast) == 2 and types.symbol_q(ast[0]) and ast[0] == "unquote":
            return ast[1]
        return qq_foldr(ast)
    if types.hash_map_q(ast) or types.symbol_q(ast):
        return types.list_(types.Symbol("quote"), ast)
    if types.vector_q(ast):
        return types.list_(types.Symbol("vec"), qq_foldr(ast))
    return ast


def eval_(ast, env):
    while True:

        dbgeval = env.get(types.Symbol("DEBUG-EVAL"), return_nil=True)
        if dbgeval is not None and dbgeval is not False:
            print("EVAL: " + printer.pr_str(ast))

        if types.symbol_q(ast):
            return env.get(ast)
        if types.vector_q(ast):
            return types.Vector(eval_(a, env) for a in ast)
        if types.hash_map_q(ast):
            return types.HashMap((k, eval_(v, env)) for k, v in ast.items())
        if not types.list_q(ast) or not ast:
            return ast  # primitive value, return unchanged

        # apply list
        a0 = ast[0]

        if types.symbol_q(a0) and a0 in specials:
            ast, env = specials[a0](ast, env)
            if env is None:
                return ast
            continue  # TCO

        ast, env = apply_(ast, env)
        if env is None:
            return ast
        # continue TCO


specials = {}


def special(name):

    def decorator(f):
        specials[name] = f

    return decorator


@special("def!")
def _(ast, env):
    a1, a2 = ast[1], ast[2]
    res = eval_(a2, env)
    return env.set(a1, res), None


@special("let*")
def _(ast, env):
    a1, a2 = ast[1], ast[2]
    let_env = Env(env)
    for k, v in types.as_pairs(a1):
        let_env.set(k, eval_(v, let_env))
    return a2, let_env


@special("quote")
def _(ast, _env):
    return ast[1], None


@special("quasiquote")
def _(ast, env):
    return quasiquote(ast[1]), env


@special("defmacro!")
def _(ast, env):
    func = eval_(ast[2], env)
    func = types.clone(func)
    func.ismacro_ = True
    return env.set(ast[1], func), env


@special("py!*")
def _(ast, _env):
    # pylint: disable-next=exec-used
    exec(compile(ast[1], "", "single"), globals())
    return None, None


@special("py*")
def _(ast, _env):
    # pylint: disable-next=eval-used
    return types.py_to_mal(eval(ast[1])), None


@special(".")
def _(ast, env):
    el = (eval_(ast[i], env) for i in range(2, len(ast)))
    # pylint: disable-next=eval-used
    f = eval(ast[1])
    return f(*el), None


@special("try*")
def _(ast, env):
    if len(ast) < 3:
        return ast[1], env
    a1, a2 = ast[1], ast[2]
    err = None
    try:
        return eval_(a1, env), None
    # pylint: disable-next=broad-exception-caught
    except Exception as exc:
        err = exc.args[0]
    catch_env = Env(env, [a2[1]], [err])
    return a2[2], catch_env


@special("do")
def _(ast, env):
    for i in range(1, len(ast) - 1):
        eval_(ast[i], env)
    return ast[-1], env


@special("if")
def _(ast, env):
    a1, a2 = ast[1], ast[2]
    cond = eval_(a1, env)
    # False == 0
    if cond is None or cond is False:
        if len(ast) > 3:
            return ast[3], env
        return None, None
    return a2, env


@special("fn*")
def _(ast, env):
    a1, a2 = ast[1], ast[2]

    def fn(*args):
        return eval_(a2, Env(env, a1, args))

    fn.ast_ = a2
    fn.gen_env_ = lambda args: Env(env, a1, args)
    return fn, None


def apply_(ast, env):
    a0 = ast[0]
    f = eval_(a0, env)
    if types.function_q(f):
        args = ast[1:]
        if hasattr(f, "ismacro_"):
            return f(*args), env
        if hasattr(f, "ast_"):
            return f.ast_, f.gen_env_(eval_(a, env) for a in args)
        return f(*(eval_(a, env) for a in args)), None
    raise TypeError("Can only apply functions")


# print
PRINT = printer.pr_str

# repl
repl_env = Env()


def rep(str_):
    return PRINT(eval_(READ(str_), repl_env))


# core.py: defined using python
for k_, v_ in core.ns.items():
    repl_env.set(types.Symbol(k_), v_)
repl_env.set(types.Symbol("eval"), lambda ast: eval_(ast, repl_env))
repl_env.set(types.Symbol("*ARGV*"), types.List(sys.argv[2:]))

# core.mal: defined using the language itself
rep('(def! *host-language* "python2")')
rep("(def! not (fn* (a) (if a false true)))")
rep('(def! load-file (fn* (f) (eval (read-string (str "(do " (slurp f) "\nnil)")))))')
rep(
    """(defmacro! cond (fn* (& xs)
  (if (> (count xs) 0)
    (list 'if (first xs)
      (if (> (count xs) 1) (nth xs 1) (throw "odd number of forms to cond"))
      (cons 'cond (rest (rest xs)))))))"""
)

if len(sys.argv) >= 2:
    rep('(load-file "' + sys.argv[1] + '")')
    sys.exit(0)

# repl loop
rep('(println (str "Mal [" *host-language* "]"))')
while True:
    try:
        line = mal_readline.readline("user> ")
        print(rep(line))
    except EOFError:
        print()
        break
    except reader.Blank:
        continue
    except types.MalException as e:
        print("Error:", printer.pr_str(e.args[0]))
    # pylint: disable-next=broad-exception-caught
    except Exception:
        # See tests/step5_tco.mal in this directory.
        print("".join(traceback.format_exception(*sys.exc_info())[0:100]))
