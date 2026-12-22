"""Advent of Code 2026 - Day 4."""

from collections import deque
from doctest import testmod
from sys import stdin

pattern: Final[str] = "roygbv"


def produces(barcode: str, instructions: str) -> bool:
    """Test if he instructions produce the barcode.

    >>> produces("rgb", "rgb")
    True
    >>> produces("rgbrgb", "rgb")
    True
    >>> produces("r??rg?", "rgb")
    True
    >>> produces("rgbr", "ro")
    False
    """
    #    print("produces", barcode, instructions)
    if not instructions:
        return False
    #    if len(barcode) % len(instructions) != 0:
    #        return False
    for i, c in enumerate(barcode):
        if c != "?" and c != instructions[i % len(instructions)]:
            return False
    #    print("Win!")
    return True


def part_a(barcode: str) -> int:
    """Return number of instructions required using BFS.

    >>> part_a("rgbrgbrgbr")
    3
    >>> part_a("?rv")
    2
    >>> part_a("o??v???y")
    5
    >>> part_a("??bg?v??")
    4
    >>> part_a("??b?????")
    1
    >>> part_a("???")
    1

    """
    # BFS search
    #    print("instructions", barcode)
    queue: deque[str] = deque([""])
    explored: set[str] = {""}
    while queue:
        b = queue.popleft()
        #        print(b, "dequeued")
        if produces(barcode, b):
            #            print("WIN!")
            return len(b)
        explored.add(b)
        if len(b) >= len(barcode):
            return 0
        next_colour = barcode[len(b)]
        if next_colour == "?":
            for c in pattern:
                if b + c not in explored:
                    #                    print("queue", b + c)
                    queue.append(b + c)
        elif b + next_colour not in explored:
            #            print("queue", b + next_colour)
            queue.append(b + next_colour)
    return 0


if __name__ == "__main__":
    testmod()
    barcodes: list[str] = [s.strip() for s in stdin.readlines()]
    print(sum(part_a(barcode) for barcode in barcodes))
    # print(part_a("rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r"))


#    print(part_a("".join(barcodes)))
