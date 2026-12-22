# Importing this module is sufficient for the 'input' builtin command
# to support readline.

import atexit
import os.path
from readline import read_history_file, set_history_length, write_history_file
import sys

if sys.version_info[0] < 3:
    # raw_input does not exist in python3
    # pylint: disable-next=undefined-variable
    readline = raw_input
else:
    readline = input

histfile = os.path.join(os.path.expanduser("~"), ".mal-history")
try:
    read_history_file(histfile)
except IOError:
    pass
set_history_length(1000)

atexit.register(write_history_file, histfile)
