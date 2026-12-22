"""Advent of Code 2026 - Day 5."""

from collections import deque
from dataclasses import dataclass
from doctest import testmod
from sys import stdin
from typing import Final


@dataclass(frozen=True)
class Digit:
    """[X] button. Add a digit."""

    value: int


@dataclass(frozen=True)
class Mul:
    """[*X] button. Multiply by a number."""

    value: int


@dataclass(frozen=True)
class Div:
    """[/X] button. Divide by a number."""

    value: int


@dataclass(frozen=True)
class Repl:
    """[X->Y] button. Replace X digits with Y."""

    before: int
    after: int


@dataclass(frozen=True)
class Oct:
    """[oct] button. Convert from decimal to octal."""


@dataclass(frozen=True)
class Bksp:
    """[bksp] button. Remove rightmost digit."""


Button = Digit | Mul | Div | Repl | Oct | Bksp


TEST_PARSE: Final[str] = "[9] [*9] [/2] [1->9] [oct] [bksp]"


def parse_button(s: str) -> Button:
    """Parse a button from a string.

    >>> [parse_button(b) for b in TEST_PARSE.split()]
    [Digit(value=9), Mul(value=9), Div(value=2), Repl(before=1, after=9), Oct(), Bksp()]
    """

    assert len(s) >= 3
    assert s[0] == "["
    assert s[-1] == "]"
    s = s[1:-1]

    if len(s) == 1:
        return Digit(int(s))
    if s[0] == "*" and len(s) == 2:
        return Mul(int(s[1]))
    if s[0] == "/" and len(s) == 2:
        return Div(int(s[1]))
    if s[1:3] == "->" and len(s) == 4:
        return Repl(int(s[0]), int(s[3]))
    if s == "bksp":
        return Bksp()
    if s == "oct":
        return Oct()
    raise ValueError("Cannot parse", s)


TEST_BUTTONS: Final[list[Button]] = [parse_button(b) for b in TEST_PARSE.split()]


def apply(x: int, button: Button) -> int:
    """Return value of applying the button.

    >>> [apply(13, b) for b in TEST_BUTTONS]
    [139, 117, 6, 93, 15, 1]
    >>> [apply(0, b) for b in TEST_BUTTONS]
    [9, 0, 0, 0, 0, 0]
    """

    match button:
        case Digit(d):
            return x * 10 + d
        case Mul(d):
            return x * d
        case Div(d):
            return x // d
        case Repl(a, b):
            ss: list[str] = [(str(b) if c == str(a) else c) for c in str(x)]
            return int("".join(ss))
        case Oct():
            return int(f"{x:o}")
        case Bksp():
            return x // 10


def part_a(buttons: list[Button], n: int) -> int:
    """Return sum of all numbers reachable in upto n button presses.

    >>> part_a(TEST_BUTTONS, 3)
    4268
    """

    found: set[int] = set()
    queue: deque[tuple[int, int]] = deque([(0, 0)])

    while queue:
        i, x = queue.popleft()
        found.add(x)
        if i >= n:
            continue
        for b in buttons:
            y = apply(x, b)
            if y not in found:
                queue.append((i + 1, y))

    return sum(found)


def part_b(buttons: list[Button], limit: int) -> int:
    """Return sum of all numbers reachable.

    Unlimited button presses but no more than limit.

    >>> part_b(TEST_BUTTONS, 9999)
    35332647
    """

    found: set[int] = set()
    queue: deque[tuple[int, int]] = deque([(0, 0)])

    while queue:
        i, x = queue.popleft()
        found.add(x)
        for b in buttons:
            y = apply(x, b)
            if y > limit:
                y = x
            if y not in found:
                queue.append((i + 1, y))

    return sum(found)


if __name__ == "__main__":
    testmod()
    buttons: list[Button] = [parse_button(s) for s in stdin.readline().split()]
    print(part_a(buttons, 3))
    print(part_b(buttons, 9999))
