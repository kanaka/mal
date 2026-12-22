import collections.abc
import dataclasses
import itertools
import operator
import time
import typing
from collections.abc import Callable, Sequence
from inspect import signature

import mal_readline
import reader
from checks import as_map_key, check_args, key_vals
from mal_types import (
    Atom,
    Boolean,
    Fn,
    Form,
    Keyword,
    List,
    Macro,
    Map,
    Nil,
    Number,
    String,
    Symbol,
    ThrownException,
    Vector,
)


ns: dict[str, Form] = {}


def built_in(name: str) -> Callable[[Callable[..., Form]], None]:

    def decorate(old_f: Callable[..., Form]) -> None:
        checker = check_args(name, signature(old_f))

        def new_f(args: Sequence[Form]) -> Form:
            checker(args)
            return old_f(*args)

        ns[name] = Fn(new_f)

    return decorate


def equality(name: str, value: Form) -> None:

    @built_in(name)
    def _(form: Form) -> Form:
        return Boolean(form is value)


equality("nil?", Nil.NIL)
equality("false?", Boolean.FALSE)
equality("true?", Boolean.TRUE)


def membership(name: str, *classes: type) -> None:

    @built_in(name)
    def _(form: Form) -> Form:
        return Boolean(isinstance(form, classes))


membership("number?", Number)
membership("symbol?", Symbol)
membership("keyword?", Keyword)
membership("string?", String)
membership("list?", List)
membership("map?", Map)
membership("atom?", Atom)
membership("vector?", Vector)
membership("macro?", Macro)
membership("sequential?", List, Vector)
membership("fn?", Fn)


# This works because isinstance(bool, int).
def arithmetic(
    name: str,
    constructor: Callable[[int], Form],
    op: Callable[[int, int], int],
) -> None:

    @built_in(name)
    def _(left: Number, right: Number) -> Form:
        return constructor(op(left, right))


arithmetic("+", Number, operator.add)
arithmetic("-", Number, operator.sub)
arithmetic("*", Number, operator.mul)
arithmetic("/", Number, operator.floordiv)
arithmetic("<", Boolean, operator.lt)
arithmetic("<=", Boolean, operator.le)
arithmetic(">", Boolean, operator.gt)
arithmetic(">=", Boolean, operator.ge)


@built_in("=")
def _(left: Form, right: Form) -> Form:
    return Boolean(left == right)


@built_in("list")
def _(*args: Form) -> Form:
    return List(args)


@built_in("vector")
def _(*args: Form) -> Form:
    return Vector(args)


@built_in("prn")
def _(*args: Form) -> Form:
    print(*args)
    return Nil.NIL


@built_in("pr-str")
def _(*args: Form) -> Form:
    return String(" ".join(str(x) for x in args))


@built_in("println")
def _(*args: Form) -> Form:
    # pylint: disable=unnecessary-dunder-call
    print(*(x.__str__(False) for x in args))
    return Nil.NIL


@built_in("empty?")
def _(seq: List | Vector) -> Form:
    return Boolean(not seq)


@built_in("count")
def _(seq: List | Vector | Nil) -> Form:
    match seq:
        case List() | Vector():
            return Number(len(seq))
        case Nil():
            return Number(0)


@built_in("read-string")
def _(line: String) -> Form:
    return reader.read(line.val)


@built_in("slurp")
def _(file_name: String) -> Form:
    with open(file_name.val, "r", encoding="utf-8") as the_file:
        return String(the_file.read())


@built_in("str")
def _(*args: Form) -> Form:
    # pylint: disable=unnecessary-dunder-call
    return String("".join(x.__str__(False) for x in args))


@built_in("atom")
def _(form: Form) -> Form:
    return Atom(form)


@built_in("deref")
def _(atom: Atom) -> Form:
    return atom.val


@built_in("reset!")
def _(atm: Atom, form: Form) -> Form:
    atm.val = form
    return form


@built_in("vec")
def _(seq: List | Vector) -> Form:
    match seq:
        case List():
            return Vector(seq)
        case Vector():
            return seq


@built_in("cons")
def _(head: Form, tail: List | Vector) -> Form:
    return List((head, *tail))


@built_in("concat")
def _(*args: List | Vector) -> Form:
    return List(itertools.chain.from_iterable(args))


@built_in("nth")
def nth(seq: List | Vector, idx: Number) -> Form:
    # Python would accept index = -1.
    if idx < 0:
        raise IndexError("tuple index out of range")
    return seq[idx]


@built_in("apply")
def _(function: Fn | Macro, *args: Form) -> Form:
    match args:
        case [*some, List() | Vector() as more]:
            return function.call((*some, *more))
        case _:
            raise TypeError("bad arguments")


@built_in("map")
def _(function: Fn, seq: List | Vector) -> Form:
    return List(function.call((x,)) for x in seq)


@built_in("throw")
def _(form: Form) -> Form:
    raise ThrownException(form)


@built_in("keyword")
def _(string: String | Keyword) -> Form:
    match string:
        case String(s):
            return Keyword(s)
        case Keyword():
            return string


@built_in("symbol")
def _(string: String | Symbol) -> Form:
    match string:
        case String(s):
            return Symbol(s)
        case Symbol():
            return string


@built_in("readline")
def _(prompt: String) -> Form:
    try:
        return String(mal_readline.input_(prompt.val))
    except EOFError:
        return Nil.NIL


@built_in("time-ms")
def _() -> Form:
    return Number(int(time.time() * 1000.0))


@built_in("meta")
def _(form: Fn | List | Map | Vector) -> Form:
    return form.meta


@built_in("with-meta")
def _(container: Fn | List | Map | Vector, meta: Form) -> Form:
    #  container = type(container)(container, meta=meta) confuses mypy.
    match container:
        case List():
            return List(container, meta=meta)
        case Vector():
            return Vector(container, meta=meta)
        case Map():
            return Map(container, meta)
        case Fn():
            return dataclasses.replace(container, meta=meta)


@built_in("seq")
def _(seq: List | Nil | String | Vector) -> Form:
    match seq:
        case List():
            return seq if seq else Nil.NIL
        case Vector():
            return List(seq) if seq else Nil.NIL
        case String(string):
            return List(String(c) for c in string) if string else Nil.NIL
        case Nil():
            return Nil.NIL


@built_in("conj")
def conj(seq: List | Vector, *forms: Form) -> Form:
    match seq:
        case Vector():
            return Vector((*seq, *forms))
        case List():
            return List((*reversed(forms), *seq))


@built_in("get")
def _(mapping: Map | Nil, key: Keyword | String) -> Form:
    match mapping:
        case Map():
            return mapping.get(key, Nil.NIL)
        case Nil():
            return Nil.NIL


@built_in("first")
def _(seq: List | Vector | Nil) -> Form:
    match seq:
        case List() | Vector():
            return seq[0] if seq else Nil.NIL
        case Nil():
            return Nil.NIL


@built_in("rest")
def _(seq: List | Vector | Nil) -> Form:
    match seq:
        case List() | Vector():
            return List(seq[1:])
        case Nil():
            return List()


@built_in("hash-map")
def _(*args: Form) -> Form:
    return Map(key_vals(as_map_key, args))


@built_in("assoc")
def _(mapping: Map, *binds: Form) -> Form:
    return Map(itertools.chain(mapping.items(), key_vals(as_map_key, binds)))


@built_in("contains?")
def _(mapping: Map, key: Keyword | String) -> Form:
    return Boolean(key in mapping)


@built_in("keys")
def _(mapping: Map) -> Form:
    return List(mapping.keys())


@built_in("vals")
def _(mapping: Map) -> Form:
    return List(mapping.values())


@built_in("dissoc")
def _(mapping: Map, *keys: Keyword | String) -> Form:
    result = Map(mapping)
    for key in keys:
        if key in result:
            del result[key]
    return result


@built_in("swap!")
def _(atm: Atom, function: Fn, *more: Form) -> Form:
    old = atm.val
    new = function.call((old, *more))
    atm.val = new
    return new


@built_in("py!*")
def _(python_statement: String) -> Form:
    # pylint: disable-next=exec-used
    exec(compile(python_statement.val, "", "single"), globals())
    return Nil.NIL


def py2mal(obj: typing.Any) -> Form:
    match obj:
        case None:
            return Nil.NIL
        case bool():
            return Boolean(obj)
        case int():
            return Number(obj)
        case str():
            return String(obj)
        case Sequence():
            return List(py2mal(x) for x in obj)
        case collections.abc.Mapping():
            result = Map()
            for py_key, py_val in obj.items():
                key = py2mal(py_key)
                if not isinstance(key, (Keyword, String)):
                    raise TypeError(f"{key} is not a valid map key")
                result[key] = py2mal(py_val)
            return result
        case _:
            raise ValueError(f"failed to translate {obj}")


@built_in("py*")
def _(python_expression: String) -> Form:
    # pylint: disable-next=eval-used
    return py2mal(eval(python_expression.val))
