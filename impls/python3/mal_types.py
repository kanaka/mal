# Named mal_types because 'types' is already a standard python module.

import dataclasses
import enum
import itertools
import re
import typing
from collections.abc import Callable, Iterable, Mapping, Sequence

if typing.TYPE_CHECKING:
    # Circular dependencies are forbidden at run time.
    import env

# The selected representations ensure that the Python == equality
# matches the MAL = equality.
# This is convenient for MAL maps, pattern matching and MAL recursive
# equality.  That is why most types are in dataclasses instead of
# NamedTuples, which compare with each other.

# pr_str is implemented here without printer.py because
# __str__ is idiomatic and gives formatted error messages soon
# (that is, without circular dependencies or evil tricks).
# So there are three ways to format a MAL object.
# str(form)
#     the default, used by pr_seq or format strings like f'{form}'
#     implemented by form.__str__(readably=True)
# form.__str__(readably=False)
#     used by some core functions via pr_seq
#     implemented by form.__str__(readably=False)
# repr(form)
#     the python representation for debugging


class Nil(enum.Enum):
    NIL = None

    def __str__(self, _readably: bool = True) -> str:
        return "nil"


class Boolean(enum.Enum):
    """
    Definitions like
      Boolean = int
      Boolean = boolNewTupe("Boolean", bool)
    would bring little benefit and cause confusion because

    >>> 1 == True
    True
    >>> isinstance(False, int)
    True
    >>> bool("") is False
    True
    """

    FALSE = False
    TRUE = True

    def __str__(self, _readably: bool = True) -> str:
        return "true" if self is self.TRUE else "false"


class Number(int):

    def __str__(self, _readably: bool = True) -> str:
        return super().__str__()


class Symbol(str):
    """
    It is convenient that MAL symbols compare to Python strings.

    >>> Symbol("a") == "a"
    True
    """

    def __str__(self, _readably: bool = True) -> str:
        # pylint: disable=invalid-str-returned
        return self


# The two other string types are wrapped in dataclasses in order to
# avoid problems with == (symbols) and pattern matching (list and
# vectors).
@dataclasses.dataclass(frozen=True, slots=True)
class String:
    val: str

    @staticmethod
    def _repl(m: re.Match[str]) -> str:
        char = m.group()
        return "\\" + ("n" if char == "\n" else char)

    def __str__(self, readably: bool = True) -> str:
        return (
            '"' + re.sub(r'[\\"\n]', String._repl, self.val) + '"'
            if readably
            else self.val
        )


@dataclasses.dataclass(frozen=True, slots=True)
class Keyword:
    val: str

    def __str__(self, _readably: bool = True) -> str:
        return ":" + self.val


class List(tuple["Form", ...]):

    def __init__(self, _: Iterable["Form"] = (), meta: "Form" = Nil.NIL) -> None:
        """Add a meta field, tuple.__new__ does the rest."""
        self.meta = meta

    def __str__(self, readably: bool = True) -> str:
        return "(" + " ".join(x.__str__(readably) for x in self) + ")"


class Vector(tuple["Form", ...]):

    def __init__(self, _: Iterable["Form"] = (), meta: "Form" = Nil.NIL) -> None:
        """Add a meta field, tuple.__new__ does the rest."""
        self.meta = meta

    def __str__(self, readably: bool = True) -> str:
        return "[" + " ".join(x.__str__(readably) for x in self) + "]"


class Map(dict[Keyword | String, "Form"]):

    def __init__(
        self,
        arg: (
            Iterable[tuple[Keyword | String, "Form"]]
            | Mapping[Keyword | String, "Form"]
        ) = (),
        meta: "Form" = Nil.NIL,
    ) -> None:
        super().__init__(arg)
        self.meta = meta

    def __str__(self, readably: bool = True) -> str:
        return (
            "{"
            + " ".join(
                x.__str__(readably) for x in itertools.chain.from_iterable(self.items())
            )
            + "}"
        )


PythonCall = Callable[[Sequence["Form"]], "Form"]


class TCOEnv(typing.NamedTuple):
    body: "Form"
    fenv: "env.Env"


@dataclasses.dataclass(frozen=True, slots=True)
class Fn:
    call: PythonCall
    tco_env: Callable[[Sequence["Form"]], TCOEnv] | None = None
    meta: "Form" = Nil.NIL

    def __str__(self, _readably: bool = True) -> str:
        return "#<function>"


@dataclasses.dataclass(frozen=True, slots=True)
class Macro:
    call: PythonCall

    def __str__(self, _readably: bool = True) -> str:
        return "#<macro>"


@dataclasses.dataclass(slots=True)
class Atom:
    val: "Form"

    def __str__(self, readably: bool = True) -> str:
        return f"(atom {self.val})"


Form = (
    Atom
    | Boolean
    | Fn
    | Keyword
    | List
    | Macro
    | Map
    | Nil
    | Number
    | String
    | Symbol
    | Vector
)


class ThrownException(Exception):
    "The argument is a Form."
