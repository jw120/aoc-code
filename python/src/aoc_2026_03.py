"""Advent of Code 2026 - Day 3."""

from doctest import testmod
from itertools import combinations
from sys import stdin

from coord import Coord


def read_map(rows: list[str]) -> tuple[int, int, set[Coord]]:
    """Read map from a list of strings.

    Returns number of columns, number of rows and a set of trees.

    >>> read_map([".#.", "..#"])
    (3, 2, {Coord(x=1, y=0), Coord(x=2, y=1)})
    """

    trees: set[Coord] = set()
    for y, row in enumerate(rows):
        trees.update(Coord(x, y) for x, c in enumerate(row) if c == "#")
    return (len(rows[0]), len(rows), trees)


def part_a(rows: int, trees: set[Coord]) -> int:
    """Count number of squares."""

    squares = 0
    for row in range(rows):
        tree_cols = [c.x for c in trees if c.y == row]
        for c1, c2 in combinations(tree_cols, 2):
            d = abs(c1 - c2)
            if Coord(c1, row - d) in trees and Coord(c2, row - d) in trees:
                squares += 1

    return squares


def part_b(trees: set[Coord]) -> int:
    """Count number of squares, allowing rotations."""

    squares: set[frozenset[Coord]] = set()
    for t1, t2 in combinations(trees, 2):
        delta = t2 - t1
        rotated_delta = Coord(delta.y, -delta.x)
        u1 = t1 + rotated_delta
        u2 = t2 + rotated_delta
        if u1 in trees and u2 in trees:
            squares.add(frozenset({t1, t2, u1, u2}))

    return len(squares)


if __name__ == "__main__":
    testmod()
    _cols, rows, trees = read_map([s.strip() for s in stdin.readlines()])
    print(part_a(rows, trees))
    print(part_b(trees))
