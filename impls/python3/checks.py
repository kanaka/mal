from collections.abc import Callable, Iterable, Iterator, Sequence
from inspect import Parameter, Signature

from mal_types import Form, Keyword, Nil, String, Symbol


def check_args(name: str, sig: Signature) -> Callable[[Sequence[Form]], None]:
    """This is only expected to work with core functions and specials."""

    for i, p in enumerate(sig.parameters.values()):
        # Python 3.14 allows issubclass(p.annotation, Form)
        assert p.annotation != Parameter.empty
        # Without KEYWORD_ONLY, VAR_POSITIONAL must come last.
        assert p.kind in (Parameter.POSITIONAL_OR_KEYWORD, Parameter.VAR_POSITIONAL)
        # The if and try* special forms make use of a default value.
        assert p.default == Parameter.empty or (
            i == len(sig.parameters) - 1 and p.default in (None, Nil.NIL)
        )

    def check1(p: Parameter, value: Form) -> None:
        if not isinstance(value, p.annotation):
            raise TypeError(f"{name}: {p.name} expected {p.annotation}, got {value}")

    def checker(args: Sequence[Form]) -> None:
        try:
            ba = sig.bind(*args)
        except TypeError as exc:
            raise TypeError(f"{name}: expected {sig}, got {args}") from exc
        for p, a in zip(sig.parameters.values(), ba.arguments.values()):
            if p.kind is Parameter.VAR_POSITIONAL:
                for x in a:
                    check1(p, x)
            else:
                check1(p, a)

    return checker


# Python 3.14 makes it possible to replace these helpers with
# isinstance(key, T).
def as_symbol(form: Form) -> Symbol:
    if not isinstance(form, Symbol):
        raise TypeError(f"expected a symbol, got {form}")
    return form


def as_map_key(form: Form) -> Keyword | String:
    if not isinstance(form, Keyword | String):
        raise TypeError(f"expected a keyword or string, got {form}")
    return form


def key_vals[T](
    as_t: Callable[[Form], T], args: Iterable[Form]
) -> Iterator[tuple[T, Form]]:
    """
    >>> list(key_vals(as_symbol, (Symbol("a"), String("b"), Symbol("c"), String("d"))))
    [('a', String(val='b')), ('c', String(val='d'))]
    >>> list(key_vals(as_map_key, (String("a"), String("b"), Keyword("c"), String("d"))))
    [(String(val='a'), String(val='b')), (Keyword(val='c'), String(val='d'))]
    """
    it = iter(args)
    for key in it:
        try:
            form = next(it)
        except StopIteration:
            # pylint: disable-next=raise-missing-from
            raise TypeError("odd bind count")
        yield as_t(key), form
