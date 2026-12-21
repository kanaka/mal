import traceback

import mal_readline
import reader
from mal_types import Form


def eval_(ast: Form) -> Form:
    # print(repr(ast))  # the result of read, as python
    return ast


def rep(source: str) -> Form:
    """Actually, only read and eval. str() is implicit on printing.

    >>> l = rep(" [ 1, 2  3 ] ")
    >>> isinstance(l, Form)
    True
    >>> f"{l}"
    '[1 2 3]'
    """
    return eval_(reader.read(source))


def main() -> None:
    while True:
        try:
            print(rep(mal_readline.input_("user> ")))
        except EOFError:
            break
        # pylint: disable-next=broad-exception-caught
        except Exception as exc:
            traceback.print_exception(exc, limit=10)


if __name__ == "__main__":
    main()
