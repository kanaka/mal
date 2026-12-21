import operator
import traceback
from collections.abc import Callable, Sequence

import mal_readline
import reader
from mal_types import (
    Fn,
    Form,
    List,
    Map,
    Number,
    Symbol,
    Vector,
)

Env = dict[str, Fn]


def eval_(ast: Form, env: Env) -> Form:
    try:
        # This fake loop reduces the diff with later steps.
        while True:
            # print(f"EVAL: {ast}", repr(ast))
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
