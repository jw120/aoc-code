"""Advent of Code 2026 - Day 2."""

from aoc_2024_01 import total_distance
from collections import Counter
from sys import stdin
from typing import Final

pattern: Final[str] = "roygbv"


def instruction_distance(position: int | None, instruction: str) -> tuple[int, int]:
    """Return new position and distance to move with given instruction."""

    distance = 0
    while True:
        if position is None:
            position = 0
            distance = 0
        else:
            position = (position + 1) % len(pattern)
            distance += 1
        if pattern[position] == instruction:
            return (position, distance)


def part_a(program: str) -> int:
    """Return distance travelled running the program."""

    position: int | None = None
    total_distance = 0
    for instruction in program:
        position, distance = instruction_distance(position, instruction)
        total_distance += distance
    return total_distance


def part_b(program: str) -> int:
    """Return distance travelled running the optimized program."""

    available: Counter[str] = Counter(program)
    position: int = 0
    total_distance = 0
    while available:
        best: tuple[str, int, int] | None = None
        for instruction in available.keys():
            p, d = instruction_distance(position, instruction)
            if best is None or d > best[2]:
                best = (instruction, p, d)
        available[best[0]] -= 1
        if available[best[0]] == 0:
            del available[best[0]]
        position = best[1]
        total_distance += best[2]
    return total_distance


if __name__ == "__main__":
    assert part_a("obbvb") == 16
    assert part_a("vbgyor") == 30
    assert part_a("vvvvvv") == 35
    program: str = stdin.readline().strip()
    print(part_a(program))
    assert part_b("rybryb") == 32
    assert part_b("vrvbvg") == 33
    assert part_b("groovyyoyo") == 55
    assert part_b("roygbvroygbvroygbv") == 103
    print(part_b(program))
