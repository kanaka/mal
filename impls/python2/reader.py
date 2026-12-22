import re

from mal_types import Symbol, keyword, list_, List, Vector, HashMap, as_pairs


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
        return None


def tokenize(string):
    tre = re.compile(
        r"""[\s,]*(~@|[\[\]{}()'`~^@]|"(?:[\\].|[^\\"])*"?|;.*|[^\s\[\]{}()'"`@,;]+)"""
    )
    return [t for t in re.findall(tre, string) if t[0] != ";"]


def _unescape(s):
    return (
        s.replace("\\\\", "\b")
        .replace('\\"', '"')
        .replace("\\n", "\n")
        .replace("\b", "\\")
    )


almost_symbols = {
    "nil": None,
    "true": True,
    "false": False,
}
number_re = re.compile(r"-?[0-9][0-9.]*$")
string_re = re.compile(r'"(?:[\\].|[^\\"])*"')


def read_atom(reader):
    token = reader.next()
    if number_re.match(token):
        return int(token)
    if re.match(string_re, token):
        return _unescape(token[1:-1])
    if token[0] == '"':
        raise TypeError("expected '\"', got EOF")
    if token[0] == ":":
        return keyword(token[1:])
    if token in almost_symbols:
        return almost_symbols[token]
    return Symbol(token)


def read_sequence(reader, start="(", end=")"):
    token = reader.next()
    if token != start:
        raise TypeError("expected '" + start + "'")

    token = reader.peek()
    while token != end:
        if not token:
            raise TypeError("expected '" + end + "', got EOF")
        yield read_form(reader)
        token = reader.peek()
    reader.next()


def read_hash_map(reader):
    lst = read_sequence(reader, "{", "}")
    return HashMap(as_pairs(lst))


def read_list(reader):
    return List(read_sequence(reader, "(", ")"))


def read_vector(reader):
    return Vector(read_sequence(reader, "[", "]"))


macros = {
    "'": "quote",
    "`": "quasiquote",
    "~": "unquote",
    "~@": "splice-unquote",
    "@": "deref",
}
openings = {
    "(": read_list,
    "[": read_vector,
    "{": read_hash_map,
}


def read_form(reader):
    token = reader.peek()
    # reader macros/transforms
    if token[0] == ";":
        reader.next()
        return None
    if token in macros:
        reader.next()
        return list_(Symbol(macros[token]), read_form(reader))
    if token == "^":
        reader.next()
        meta = read_form(reader)
        return list_(Symbol("with-meta"), read_form(reader), meta)

    if token in (")", "]", "}"):
        raise TypeError("unexpected '" + token + "'")
    if token in openings:
        return openings[token](reader)

    # atom
    return read_atom(reader)


def read_str(str_):
    tokens = tokenize(str_)
    if len(tokens) == 0:
        raise Blank("Blank Line")
    return read_form(Reader(tokens))
