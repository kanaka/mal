# pylint: disable=invalid-name
# Disabled because the file name contains a capital letter.  Ideally,
# we would check the rest of the module, but this does not matter much
# as step9 is almost identical.

import functools
import sys
import traceback
from collections.abc import Callable, Sequence
from inspect import signature
from typing import Concatenate

import core
import mal_readline
import reader
from checks import as_symbol, check_args, key_vals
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
) -> Callable[[Callable[Concatenate[Env, ...], SpecialResult]], None]:

    def register(f: Callable[Concatenate[Env, ...], SpecialResult]) -> None:
        sig = signature(f)
        sig = sig.replace(parameters=tuple(sig.parameters.values())[1:])
        checker = check_args(name, sig)

        def wrapper(args: Sequence[Form], env: Env) -> SpecialResult:
            checker(args)
            return f(env, *args)

        specials[name] = wrapper

    return register


@special("def!")
def _(env: Env, key: Symbol, form: Form) -> SpecialResult:
    value = eval_(form, env)
    env[key] = value
    return value


@special("let*")
def _(env: Env, binds: List | Vector, form: Form) -> SpecialResult:
    let_env = env.new_child()
    for key, value in key_vals(as_symbol, binds):
        let_env[key] = eval_(value, let_env)
    return TCOEnv(form, let_env)


@special("do")
def _(env: Env, *args: Form) -> SpecialResult:
    match args:
        case [*forms, last]:
            for form in forms:
                eval_(form, env)
            return TCOEnv(last, env)
        case _:
            raise TypeError("do: no argument")


@special("if")
def _(env: Env, test: Form, then: Form, optional_else: Form = Nil.NIL) -> SpecialResult:
    if eval_(test, env) in (Nil.NIL, Boolean.FALSE):
        return TCOEnv(optional_else, env)
    return TCOEnv(then, env)


@special("fn*")
def _(env: Env, parameters: List | Vector, body: Form) -> SpecialResult:
    # inspect.Signature.bind is tempting but
    # * require Python identifiers as parameter names
    # * variable length arguments are returned as tuples, not List

    # The new structure convinces mypy.
    parms: tuple = parameters
    for parm in parms:
        if not isinstance(parm, Symbol):
            raise TypeError(f"fn*: {parm} is not a symbol")

    def fenv(f_args: Sequence[Form]) -> TCOEnv:
        return TCOEnv(body, env.call_env(parms, f_args))

    def call(f_args: Sequence[Form]) -> Form:
        return eval_(*fenv(f_args))

    return Fn(call, fenv)


@special("quote")
def _(_env: Env, form: Form) -> SpecialResult:
    return form


def qq_loop(acc: List, elt: Form) -> List:
    match elt:
        case List([Symbol("splice-unquote"), form]):
            return List((Symbol("concat"), form, acc))
        case List([Symbol("splice-unquote"), *args]):
            raise TypeError(f"splice-unquote: bad arguments: {args}")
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
        case List([Symbol("unquote"), *args]):
            raise TypeError(f"unquote: bad arguments: {args}")
        case List():
            return qq_foldr(ast)
        case _:
            return ast


@special("quasiquote")
def _(env: Env, form: Form) -> SpecialResult:
    return TCOEnv(quasiquote(form), env)


@special("defmacro!")
def _(env: Env, key: Symbol, form: Form) -> SpecialResult:
    fun = eval_(form, env)
    if not isinstance(fun, Fn):
        raise TypeError(f"defmacro!: {fun} is not a function")
    macro = Macro(fun.call)
    env[key] = macro
    return macro


@special("try*")
def _(env: Env, test: Form, optional_catch: List | None = None) -> SpecialResult:
    match optional_catch:
        case None:
            return TCOEnv(test, env)
        case List([Symbol("catch*"), Symbol() as key, handler]):
            try:
                return eval_(test, env)
            except ThrownException as exc:
                value = exc.args[0]
            # pylint: disable-next=broad-exception-caught
            except Exception as exc:
                value = String(exc.args[0])
            return TCOEnv(handler, env.new_child({key: value}))
        case _:
            raise TypeError(f"try*: bad catch list: {optional_catch}")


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
    def _(form: Form) -> Form:
        return eval_(form, repl_env)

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
