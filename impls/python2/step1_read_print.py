import sys
import traceback

import mal_readline
import printer
import reader

# read
READ = reader.read_str


# eval
def eval_(ast):
    return ast


# print
PRINT = printer.pr_str


# repl
def rep(str_):
    return PRINT(eval_(READ(str_)))


# repl loop
while True:
    try:
        line = mal_readline.readline("user> ")
        print(rep(line))
    except EOFError:
        print()
        break
    except reader.Blank:
        continue
    # pylint: disable-next=broad-exception-caught
    except Exception:
        print("".join(traceback.format_exception(*sys.exc_info())))
