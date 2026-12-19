from collections.abc import Callable, Iterable, Iterator

from mal_types import Form, Keyword, String, Symbol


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
