import mal_readline


# read
def read_(str_):
    return str_


# eval
def eval_(ast):
    return ast


# print
def print_(exp):
    return exp


# repl
def rep(str_):
    return print_(eval_(read_(str_)))


# repl loop
while True:
    try:
        line = mal_readline.readline("user> ")
        print(rep(line))
    except EOFError:
        print()
        break
