import operator
import time
from itertools import chain

import mal_types as types
from mal_types import MalException, List, Vector
import mal_readline
import reader
import printer


# Errors/Exceptions
def throw(obj):
    raise MalException(obj)


# String functions
def pr_str(*args):
    return printer.pr_list(args, " ", True)


def do_str(*args):
    return printer.pr_list(args, "", False)


def prn(*args):
    print(printer.pr_list(args, " ", True))


def println(*args):
    print(printer.pr_list(args, " ", False))


def core_readline(prompt):
    try:
        return mal_readline.readline(prompt)
    except EOFError:
        return None


def slurp(path):
    # The encoding argument does not exist in python2.
    # pylint: disable-next=unspecified-encoding
    with open(path) as f:
        return f.read()


# Hash map functions
def assoc(src_hm, *key_vals):
    hm = types.HashMap(src_hm)
    hm.update(types.as_pairs(key_vals))
    return hm


def dissoc(src_hm, *keys):
    hm = types.HashMap(src_hm)
    for key in keys:
        hm.pop(key, None)
    return hm


def get(hm, key):
    if hm is not None:
        return hm.get(key)
    return None


contains_q = types.HashMap.__contains__

Keys = List


def vals(hm):
    return List(hm.values())


# Sequence functions
def cons(x, seq_):
    return concat((x,), seq_)


def concat(*lsts):
    return List(chain(*lsts))


nth = tuple.__getitem__


def first(lst):
    if lst:
        return lst[0]
    # lst is nil or empty
    return None


def rest(lst):
    if lst:
        it = iter(lst)
        next(it)
        return List(it)
    # lst is nil or empty
    return List()


empty_q = operator.not_


def count(lst):
    if types.nil_q(lst):
        return 0
    return len(lst)


def apply(f, *args):
    return f(*chain(args[:-1], args[-1]))


def mapf(f, lst):
    return List(map(f, lst))


def conj(lst, *args):
    if types.list_q(lst):
        return concat(reversed(args), lst)
    return Vector(chain(lst, args))


def seq(obj):
    if not obj:
        return None  # obj is nil, (), [] or ""
    if types.list_q(obj):
        return obj
    if types.vector_q(obj) or types.string_q(obj):
        return List(obj)
    raise TypeError("seq: called on non-sequence")


# Metadata functions
def with_meta(obj, meta_):
    new_obj = types.clone(obj)
    new_obj.__meta__ = meta_
    return new_obj


def meta(obj):
    return getattr(obj, "__meta__", None)


# Atoms functions
def deref(atm):
    return atm.val


def reset_bang(atm, val):
    atm.val = val
    return atm.val


def swap_bang(atm, f, *args):
    atm.val = f(atm.val, *args)
    return atm.val


ns = {
    "=": types.equal_q,
    "throw": throw,
    "nil?": types.nil_q,
    "true?": types.true_q,
    "false?": types.false_q,
    "number?": types.number_q,
    "string?": types.string_q,
    "symbol": types.Symbol,
    "symbol?": types.symbol_q,
    "keyword": types.keyword,
    "keyword?": types.keyword_q,
    "fn?": lambda x: (types.function_q(x) and not hasattr(x, "ismacro_")),
    "macro?": lambda x: (types.function_q(x) and hasattr(x, "ismacro_")),
    "pr-str": pr_str,
    "str": do_str,
    "prn": prn,
    "println": println,
    "readline": core_readline,
    "read-string": reader.read_str,
    "slurp": slurp,
    "<": operator.lt,
    "<=": operator.le,
    ">": operator.gt,
    ">=": operator.ge,
    "+": operator.add,
    "-": operator.sub,
    "*": operator.mul,
    "/": operator.floordiv,
    "time-ms": lambda: int(time.time() * 1000),
    "list": types.list_,
    "list?": types.list_q,
    "vector": types.vector,
    "vector?": types.vector_q,
    "hash-map": types.hash_map,
    "map?": types.hash_map_q,
    "assoc": assoc,
    "dissoc": dissoc,
    "get": get,
    "contains?": contains_q,
    "keys": Keys,
    "vals": vals,
    "sequential?": types.sequential_q,
    "cons": cons,
    "concat": concat,
    "vec": Vector,
    "nth": nth,
    "first": first,
    "rest": rest,
    "empty?": empty_q,
    "count": count,
    "apply": apply,
    "map": mapf,
    "conj": conj,
    "seq": seq,
    "with-meta": with_meta,
    "meta": meta,
    "atom": types.Atom,
    "atom?": types.atom_q,
    "deref": deref,
    "reset!": reset_bang,
    "swap!": swap_bang,
}
