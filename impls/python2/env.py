# Environment
from mal_types import List


class Env:

    def __init__(self, outer=None, binds=None, exprs=None):
        """If binds is not None, exprs must be an iterable.."""
        self.data = {}
        self.outer = outer

        if binds:
            exprs_it = iter(exprs)
            for i, b in enumerate(binds):
                if b == "&":
                    # binds may be a non-list iterable
                    self.data[binds[i + 1]] = List(exprs_it)
                    break
                self.data[b] = next(exprs_it)

    def set(self, key, value):
        self.data[key] = value
        return value

    def get(self, key, return_nil=False):
        # Python prefers iteration over recursion.
        env = self
        while key not in env.data:
            env = env.outer
            if env is None:
                if return_nil:
                    return None
                raise KeyError("'" + key + "' not found")
        return env.data[key]
