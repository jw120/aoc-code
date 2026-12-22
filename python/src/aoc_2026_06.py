"""Advent of Code 2026 - Day 6."""

from dataclasses import dataclass
from doctest import testmod
from sys import stdin
from typing import Final

from coord import Coord

type Graph = dict[int, set[int]]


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


def parse_graph(s: str) -> Graph:
    """Parse input into a graph (with reverse connections)."""

    lights: list[Light] = [parse_light(t.strip()) for t in s.split("\n")]
    nodes: set[int] = {light.id for light in lights}
    for light in lights:
        nodes |= light.out
    graph: Graph = {n: set() for n in nodes}
    for light in lights:
        for out in light.out:
            graph[light.id].add(out)
            graph[out].add(light.id)
    return graph


TEST_DATA: Final[str] = "7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3"


def part_a(graph: Graph) -> int:
    """Return id of central light.

    >>> part_a(parse_graph(TEST_DATA))
    6
    """

    # Strip off edge vertices (degree of 2 or 3) until only the middle node remains
    while len(graph) > 1:
        edge_ids: set[int] = {n for n, out in graph.items() if len(out) < 4}
        graph = {n: out - edge_ids for n, out in graph.items() if n not in edge_ids}

    return graph.popitem()[0]


def part_b(_graph: Graph, _n1: Coord, _n2: Coord, _n3: Coord, _target: int) -> Coord:
    """Return coordinate of target light given coordinates of lights 1, 2 and 3.

    #>>> part_b(parse_graph(TEST_DATA), Coord(11, 20), Coord(10, 22), Coord(12, 20), 7)
    #Coord(12, 20)
    """

    return Coord.origin()


if __name__ == "__main__":
    testmod()
    graph = parse_graph(stdin.read().strip())
    print(part_a(graph))
    print(part_b(graph, Coord(47, 30), Coord(29, 59), Coord(56, 35), 2026))
