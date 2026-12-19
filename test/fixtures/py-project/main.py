import os
import sys

from pkg.util import helper


class Point:
    def __init__(self, x: int, y: int) -> None:
        self.x = x
        self.y = y

    @classmethod
    def origin(cls) -> "Point":
        return cls(0, 0)

    def total(self) -> int:
        return helper(self.x) + self.y


def show(p: Point) -> str:
    label = "point:\n"
    return label + str(p.total() + len(os.sep) + len(sys.argv))


def broken() -> None:
    types.CodeType  # unresolved on purpose
