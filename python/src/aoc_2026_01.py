"""Advent of Code 2026 - Day 2."""

from collections import Counter
from math import prod
from sys import stdin


def part_a(c: Counter[int]) -> int:
    """Return product of three most common numbers."""

    return prod(x[0] for x in c.most_common(3))


def part_b(c: Counter[int]) -> int:
    """Return product of three least common numbers."""
    return prod(x[0] for x in c.most_common()[-3:])


if __name__ == "__main__":
    counts: Counter[int] = Counter(int(line) for line in stdin)
    print(part_a(counts))
    print(part_b(counts))
