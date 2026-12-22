"""Advent of Code 2026 - Day 6."""

from dataclasses import dataclass
from doctest import testmod
from sys import stdin
from typing import Final


@dataclass(frozen=True)
class Light:
    """Representation of a light."""

    id: int
    out: set[int]


def parse_light(s: str) -> Light:
    """Parse an input line to a light.

    >>> parse_light("7-8")
    Light(id=7, out={8})
    >>> parse_light("5-7,6,2")
    Light(id=5, out={2, 6, 7})
    """

    x, _, ys = s.partition("-")
    return Light(id=int(x), out={int(y) for y in ys.split(",")})


TEST_LINES: Final[list[str]] = ["7-8", "6-9,8", "1-4,6", "5-7,6,2", "9-2,4", "3-1", "8-3"]
TEST_LIGHTS: Final[list[Light]] = [parse_light(line) for line in TEST_LINES]


def part_a(lights: list[Light]) -> int:
    """Return id of central light.

    >>> part_a(TEST_LIGHTS)
    6
    """

    # Build the full graph by adding reverse connections
    nodes: set[int] = {light.id for light in lights}
    for light in lights:
        nodes |= light.out
    graph: dict[int, set[int]] = {n: set() for n in nodes}
    for light in lights:
        for out in light.out:
            graph[light.id].add(out)
            graph[out].add(light.id)

    # Strip off edge vertices (degree of 2 or 3) until only the middle node remains
    while len(graph) > 1:
        edge_ids: set[int] = {n for n, out in graph.items() if len(out) < 4}
        graph = {n: out - edge_ids for n, out in graph.items() if n not in edge_ids}

    return graph.popitem()[0]


if __name__ == "__main__":
    testmod()
    lights: list[Light] = [parse_light(s.strip()) for s in stdin.readlines()]
    print(part_a(lights))
