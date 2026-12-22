from itertools import chain

import mal_types as types


def _escape(s):
    return s.replace("\\", "\\\\").replace('"', '\\"').replace("\n", "\\n")


def pr_str(obj, print_readably=True):
    # pylint: disable=too-many-return-statements
    _r = print_readably
    if types.list_q(obj):
        return "(" + pr_list(obj, " ", _r) + ")"
    if types.vector_q(obj):
        return "[" + pr_list(obj, " ", _r) + "]"
    if types.hash_map_q(obj):
        ret = pr_list(chain.from_iterable(obj.items()), " ", _r)
        return "{" + ret + "}"
    if types.keyword_q(obj):
        return ":" + obj[1:]
    if types.string_q(obj):
        if _r:
            return '"' + _escape(obj) + '"'
        return obj
    if types.nil_q(obj):
        return "nil"
    if types.true_q(obj):
        return "true"
    if types.false_q(obj):
        return "false"
    if types.atom_q(obj):
        return "(atom " + pr_str(obj.val, _r) + ")"
    return str(obj)


def pr_list(iterable, separator, readably):
    return separator.join(pr_str(exp, readably) for exp in iterable)
