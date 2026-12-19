# pylint: disable=invalid-name
# Disabled because the file name contains a capital letter.  Ideally,
# we would check the rest of the module, but this does not matter much
# as step9 is almost identical.

import functools
import sys
import traceback
from collections.abc import Callable, Sequence

import core
import mal_readline
import reader
from checks import as_symbol, key_vals
from env import Env
from mal_types import (
    Boolean,
    Fn,
    Form,
    List,
    Macro,
    Map,
    Nil,
    String,
    Symbol,
    TCOEnv,
    ThrownException,
    Vector,
)

# Special forms return either a final result or a new TCO context.
SpecialResult = TCOEnv | Form
specials = dict[str, Callable[[Sequence[Form], Env], SpecialResult]]()


def special(
    name: str,
) -> Callable[[Callable[[Sequence[Form], Env], SpecialResult]], None]:

    def register(f: Callable[[Sequence[Form], Env], SpecialResult]) -> None:
        specials[name] = f

    return register


@special("def!")
def _(args: Sequence[Form], env: Env) -> SpecialResult:
    match args:
        case [Symbol() as key, form]:
            value = eval_(form, env)
            env[key] = value
            return value
        case _:
            raise TypeError("def!: bad arguments")


@special("let*")
def _(args: Sequence[Form], env: Env) -> SpecialResult:
    match args:
        case [List() | Vector() as binds, form]:
            let_env = env.new_child()
            for key, value in key_vals(as_symbol, binds):
                let_env[key] = eval_(value, let_env)
            return form, let_env
        case _:
            raise TypeError("let*: bad arguments")


@special("do")
def _(args: Sequence[Form], env: Env) -> SpecialResult:
    match args:
        case [*forms, last]:
            for form in forms:
                eval_(form, env)
            return TCOEnv(last, env)
        case _:
            raise TypeError("do: no argument")


@special("if")
def _(args: Sequence[Form], env: Env) -> SpecialResult:
    if 2 <= len(args) <= 3:
        if eval_(args[0], env) in (Nil.NIL, Boolean.FALSE):
            if len(args) == 3:
                return TCOEnv(args[2], env)
            return Nil.NIL
        return TCOEnv(args[1], env)
    raise TypeError("if: bad argument count")


@special("fn*")
def _(args: Sequence[Form], env: Env) -> SpecialResult:
    match args:
        case [List() | Vector() as forms, body]:
            # The new structure convinces mypy.
            parms = []
            for parm in forms:
                if not isinstance(parm, Symbol):
                    raise TypeError(f"fn*: {parm} is not a symbol")
                parms.append(parm)

            def fenv(f_args: Sequence[Form]) -> TCOEnv:
                return TCOEnv(body, env.call_env(parms, f_args))

            def call(f_args: Sequence[Form]) -> Form:
                return eval_(*fenv(f_args))

            return Fn(call, fenv)
        case _:
            raise TypeError("fn*: bad arguments")


@special("quote")
def _(args: Sequence[Form], _env: Env) -> SpecialResult:
    match args:
        case [form]:
            return form
        case _:
            raise TypeError("quote: bad arguments")


def qq_loop(acc: List, elt: Form) -> List:
    match elt:
        case List([Symbol("splice-unquote"), form]):
            return List((Symbol("concat"), form, acc))
        case List([Symbol("splice-unquote"), *_]):
            raise TypeError("splice-unquote: bad arguments")
        case _:
            return List((Symbol("cons"), quasiquote(elt), acc))


def qq_foldr(forms: Sequence[Form]) -> List:
    return functools.reduce(qq_loop, reversed(forms), List())


def quasiquote(ast: Form) -> Form:
    match ast:
        case Map() | Symbol():
            return List((Symbol("quote"), ast))
        case Vector():
            return List((Symbol("vec"), qq_foldr(ast)))
        case List([Symbol("unquote"), form]):
            return form
        case List([Symbol("unquote"), *_]):
            raise TypeError("unquote: bad arguments")
        case List():
            return qq_foldr(ast)
        case _:
            return ast


@special("quasiquote")
def _(args: Sequence[Form], env: Env) -> SpecialResult:
    match args:
        case [form]:
            return TCOEnv(quasiquote(form), env)
        case _:
            raise TypeError("quasiquote: bad arguments")


@special("defmacro!")
def _(args: Sequence[Form], env: Env) -> SpecialResult:
    match args:
        case [Symbol() as key, form]:
            fun = eval_(form, env)
            if not isinstance(fun, Fn):
                raise TypeError(f"defmacro!: {fun} is not a function")
            macro = Macro(fun.call)
            env[key] = macro
            return macro
        case _:
            raise TypeError("defmacro!: bad arguments")


@special("try*")
def _(args: Sequence[Form], env: Env) -> SpecialResult:
    match args:
        case [test]:
            return TCOEnv(test, env)
        case [test, List([Symbol("catch*"), Symbol() as key, handler])]:
            try:
                return eval_(test, env)
            except ThrownException as exc:
                value = exc.args[0]
            # pylint: disable-next=broad-exception-caught
            except Exception as exc:
                value = String(exc.args[0])
            return TCOEnv(handler, env.new_child({key: value}))
        case _:
            raise TypeError("try*: bad arguments")


def eval_(ast: Form, env: Env) -> Form:
    try:
        while True:
            if env.get("DEBUG-EVAL") not in (None, Nil.NIL, Boolean.FALSE):
                print(f"EVAL: {ast}")  # , repr(ast))
                env.debug(max_keys=10, max_outers=3)
            match ast:
                case Symbol():
                    if (value := env.get(ast)) is not None:
                        return value
                    raise KeyError(f"'{ast}' not found")
                case Map():
                    return Map((k, eval_(v, env)) for k, v in ast.items())
                case Vector():
                    return Vector(eval_(x, env) for x in ast)
                case List([first, *args]):
                    if isinstance(first, Symbol) and (spec := specials.get(first)):
                        match spec(args, env):
                            case TCOEnv(ast, env):
                                pass
                            case final_result:
                                return final_result
                    else:
                        match eval_(first, env):
                            case Macro(call):
                                ast = call(args)
                            case Fn(tco_env=tco_env) if tco_env is not None:
                                ast, env = tco_env(tuple(eval_(x, env) for x in args))
                            case Fn(call):
                                return call(tuple(eval_(x, env) for x in args))
                            case not_fun:
                                raise TypeError(f"cannot apply {not_fun}")
                case _:
                    return ast
    # pylint: disable-next=broad-exception-caught
    except Exception as exc:
        exc.add_note(f"while evaluating {ast}")
        raise


def rep(source: str, env: Env) -> Form:
    """Actually, only read and eval. str() is implicit on printing.

    >>> l = rep(" [ 1, 2  3 ] ", Env())
    >>> isinstance(l, Form)
    True
    >>> f"{l}"
    '[1 2 3]'
    """
    return eval_(reader.read(source), env)


def main() -> None:
    repl_env = Env(core.ns)  # Modifying ns is OK.

    @core.built_in("eval")
    def _(args: Sequence[Form]) -> Form:
        match args:
            case [form]:
                return eval_(form, repl_env)
            case _:
                raise TypeError("bad arguments")

    rep("(def! not (fn* (a) (if a false true)))", repl_env)
    rep(
        """(def! load-file (fn* (f)
        (eval (read-string (str "(do " (slurp f) "\nnil)")))))""",
        repl_env,
    )
    rep(
        """(defmacro! cond (fn* (& xs) (if (> (count xs) 0)
        (list 'if (first xs) (if (> (count xs) 1) (nth xs 1)
        (throw "odd number of forms to cond"))
        (cons 'cond (rest (rest xs)))))))""",
        repl_env,
    )
    rep('(def! *host-language* "python3")', repl_env)
    match sys.argv:
        case _, file_name, *args:
            repl_env["*ARGV*"] = List(String(a) for a in args)
            rep(f'(load-file "{file_name}")', repl_env)
        case _:
            repl_env["*ARGV*"] = List()
            rep('(println (str "Mal [" *host-language* "]"))', repl_env)
            while True:
                try:
                    print(rep(mal_readline.input_("user> "), repl_env))
                except EOFError:
                    break
                # pylint: disable-next=broad-exception-caught
                except Exception as exc:
                    traceback.print_exception(exc, limit=10)


if __name__ == "__main__":
    main()
