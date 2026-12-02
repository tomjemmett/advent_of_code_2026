from collections import Counter


def day02(file_type):
    with open(f"inputs/{file_type}/02.txt") as f:
        input = f.read().strip()

    p1 = part1(input)
    p2 = part2(input)

    return p1, p2


WAYPOINTS = "roygbv"


def distance(from_c, to_c):
    if from_c == to_c:
        return 6
    return (WAYPOINTS.index(to_c) - WAYPOINTS.index(from_c)) % 6


def part1(input):
    (pos, acc) = ("r", 0)
    for c in input:
        acc += distance(pos, c)
        pos = c
    return acc


def part2(input):
    (pos, acc) = ("r", 0)
    m = Counter(input)
    while m:
        p = max(m, key=lambda c: distance(pos, c))
        acc += distance(pos, p)
        pos = p
        if m[p] == 1:
            del m[p]
        else:
            m[p] -= 1
    return acc


if __name__ == "__main__":
    print("sample: ", day02("sample"))
    print("actual: ", day02("actual"))
