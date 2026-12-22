import copy

# General functions


def equal_q(a, b):
    if sequential_q(a):
        return (
            sequential_q(b)
            and len(a) == len(b)
            and all(equal_q(a[k], b[k]) for k in range(len(a)))
        )
    if hash_map_q(a):
        return (
            hash_map_q(b)
            and len(a) == len(b)
            and all(k in b and equal_q(v, b[k]) for k, v in a.items())
        )
    # Symbol("a") == "a"
    # True == 1
    # pylint: disable-next=unidiomatic-typecheck
    return type(a) == type(b) and a == b


def sequential_q(seq):
    return list_q(seq) or vector_q(seq)


def clone(obj):
    if callable(obj):

        def fn(*args):
            return obj(*args)

        if hasattr(obj, "ast_"):
            fn.ast_ = obj.ast_
            fn.gen_env_ = obj.gen_env_
        return fn
    return copy.copy(obj)


#
# Exception type
#


class MalException(Exception):
    pass


# Scalars
def nil_q(exp):
    return exp is None


def true_q(exp):
    return exp is True


def false_q(exp):
    return exp is False


def string_q(exp):
    # isinstance(Symbol("a"), str)
    # pylint: disable-next=unidiomatic-typecheck
    return type(exp) == str and not exp.startswith(KEYWORD_PREFIX)


def number_q(exp):
    # isinstance(False, int)
    # pylint: disable-next=unidiomatic-typecheck
    return type(exp) == int


# Symbols
class Symbol(str):
    pass


def symbol_q(exp):
    return isinstance(exp, Symbol)


# Keywords
# A specially prefixed string
KEYWORD_PREFIX = "\x7f"


def keyword(str_):
    if str_.startswith(KEYWORD_PREFIX):
        return str_
    return KEYWORD_PREFIX + str_


def keyword_q(exp):
    # isinstance(Symbol("a"), str)
    # pylint: disable-next=unidiomatic-typecheck
    return type(exp) == str and exp.startswith(KEYWORD_PREFIX)


# Functions
# are just python functions, with
# * no attributes (core functions)
# * ast_ and gen_env_ attributes (user-defined functions)
# * ast_, gen_env_ and ismacro_ attributes (macro).
function_q = callable


# lists
class List(tuple):
    pass


def list_(*vals):
    return List(vals)


def list_q(exp):
    return isinstance(exp, List)


# vectors
class Vector(tuple):
    pass


def vector(*vals):
    return Vector(vals)


def vector_q(exp):
    return isinstance(exp, Vector)


# Hash maps
class HashMap(dict):
    pass


def hash_map(*key_vals):
    return HashMap(as_pairs(key_vals))


def hash_map_q(exp):
    return isinstance(exp, HashMap)


def as_pairs(iterable):
    """k0, v0, k1, v1..  ->  (k0, v0), (k1, v1).."""
    it = iter(iterable)
    return zip(it, it)


# atoms
class Atom:
    # pylint: disable=too-few-public-methods
    def __init__(self, val):
        self.val = val


def atom_q(exp):
    return isinstance(exp, Atom)


def py_to_mal(obj):
    if isinstance(obj, (tuple, list)):
        return List(py_to_mal(x) for x in obj)
    if isinstance(obj, dict):
        return HashMap((py_to_mal(k), py_to_mal(v)) for k, v in obj.items())
    return obj
