import re

from mal_types import _symbol, _keyword, _list, List, Vector, Hash_Map, asPairs


class Blank(Exception):
    pass


class Reader:
    def __init__(self, tokens, position=0):
        self.tokens = tokens
        self.position = position

    def next(self):
        self.position += 1
        return self.tokens[self.position - 1]

    def peek(self):
        if len(self.tokens) > self.position:
            return self.tokens[self.position]
        else:
            return None


def tokenize(str):
    tre = re.compile(
        r"""[\s,]*(~@|[\[\]{}()'`~^@]|"(?:[\\].|[^\\"])*"?|;.*|[^\s\[\]{}()'"`@,;]+)"""
    )
    return [t for t in re.findall(tre, str) if t[0] != ";"]


def _unescape(s):
    return (
        s.replace("\\\\", "\b")
        .replace('\\"', '"')
        .replace("\\n", "\n")
        .replace("\b", "\\")
    )


def read_atom(reader):
    int_re = re.compile(r"-?[0-9]+$")
    float_re = re.compile(r"-?[0-9][0-9.]*$")
    string_re = re.compile(r'"(?:[\\].|[^\\"])*"')
    token = reader.next()
    if re.match(int_re, token):
        return int(token)
    elif re.match(float_re, token):
        return int(token)
    elif re.match(string_re, token):
        return _unescape(token[1:-1])
    elif token[0] == '"':
        raise Exception("expected '\"', got EOF")
    elif token[0] == ":":
        return _keyword(token[1:])
    elif token == "nil":
        return None
    elif token == "true":
        return True
    elif token == "false":
        return False
    else:
        return _symbol(token)


def read_sequence(reader, start="(", end=")"):
    token = reader.next()
    if token != start:
        raise Exception("expected '" + start + "'")

    token = reader.peek()
    while token != end:
        if not token:
            raise Exception("expected '" + end + "', got EOF")
        yield read_form(reader)
        token = reader.peek()
    reader.next()


def read_hash_map(reader):
    lst = read_sequence(reader, "{", "}")
    return Hash_Map(asPairs(lst))


def read_list(reader):
    return List(read_sequence(reader, "(", ")"))


def read_vector(reader):
    return Vector(read_sequence(reader, "[", "]"))


def read_form(reader):
    token = reader.peek()
    # reader macros/transforms
    if token[0] == ";":
        reader.next()
        return None
    elif token == "'":
        reader.next()
        return _list(_symbol("quote"), read_form(reader))
    elif token == "`":
        reader.next()
        return _list(_symbol("quasiquote"), read_form(reader))
    elif token == "~":
        reader.next()
        return _list(_symbol("unquote"), read_form(reader))
    elif token == "~@":
        reader.next()
        return _list(_symbol("splice-unquote"), read_form(reader))
    elif token == "^":
        reader.next()
        meta = read_form(reader)
        return _list(_symbol("with-meta"), read_form(reader), meta)
    elif token == "@":
        reader.next()
        return _list(_symbol("deref"), read_form(reader))

    # list
    elif token == ")":
        raise Exception("unexpected ')'")
    elif token == "(":
        return read_list(reader)

    # vector
    elif token == "]":
        raise Exception("unexpected ']'")
    elif token == "[":
        return read_vector(reader)

    # hash-map
    elif token == "}":
        raise Exception("unexpected '}'")
    elif token == "{":
        return read_hash_map(reader)

    # atom
    else:
        return read_atom(reader)


def read_str(str):
    tokens = tokenize(str)
    if len(tokens) == 0:
        raise Blank("Blank Line")
    return read_form(Reader(tokens))
