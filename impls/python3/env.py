from collections import ChainMap
from collections.abc import Sequence
from typing import Self

from mal_types import Form, List, pr_seq


class Env(ChainMap[str, Form]):

    def call_env(self, parms: Sequence[str], args: Sequence[Form]) -> Self:
        match parms:
            case [*required, "&", rest]:
                if len(args) < len(required):
                    raise TypeError(
                        "not enough arguments for fn*["
                        + " ".join(parms)
                        + "]: "
                        + pr_seq(args)
                    )
                fn_env = self.new_child(dict(zip(required, args)))
                fn_env[rest] = List(args[len(required) :])
                return fn_env
            case _:
                if len(args) != len(parms):
                    raise TypeError(
                        "bad argument count for fn*["
                        + " ".join(parms)
                        + "]: "
                        + pr_seq(args)
                    )
                return self.new_child(dict(zip(parms, args)))

    def debug(self, max_keys: int, max_outers: int) -> None:
        """
        >>> env = Env({"a": List(), "b": List()})
        >>> env = env.new_child({"d": List()})
        >>> env.debug(3, 3)
         ENV: d=()
         ENV: a=() b=()
        """
        for i in range(0, min(max_outers, len(self.maps))):
            outer = self.maps[i]
            kvs = []
            for k, v in outer.items():
                kvs.append(f"{k}={v}")
                if max_keys < len(kvs):
                    break
            print(" ENV:", *kvs)
