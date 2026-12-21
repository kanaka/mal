import operator
import traceback
from collections.abc import Callable, Sequence
from inspect import signature
from typing import Concatenate

import mal_readline
import reader
from checks import as_symbol, check_args, key_vals
from env import Env
from mal_types import (
    Boolean,
    Fn,
    Form,
    List,
    Map,
    Nil,
    Number,
    Symbol,
    Vector,
)

SpecialResult = Form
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
    return eval_(form, let_env)


def eval_(ast: Form, env: Env) -> Form:
    try:
        # This fake loop reduces the diff with later steps.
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
                        return spec(args, env)
                    match eval_(first, env):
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
    repl_env = Env()

    def arithmetic(name: str, op: Callable[[int, int], int]) -> None:

        def new_f(args: Sequence[Form]) -> Form:
            match args:
                case Number(left), Number(right):
                    return Number(op(left, right))
                case _:
                    raise TypeError(f"{name}: bad arguments: {args}")

        repl_env[name] = Fn(new_f)

    arithmetic("+", operator.add)
    arithmetic("-", operator.sub)
    arithmetic("*", operator.mul)
    arithmetic("/", operator.floordiv)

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
