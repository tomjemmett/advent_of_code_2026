from collections import Counter
from math import prod


def day01(file_type):
    with open(f"inputs/{file_type}/01.txt") as f:
        xs = f.read().split("\n")

    d = Counter([int(i) for i in xs]).most_common()

    p1 = prod(i for i, _ in d[:3])
    p2 = prod(i for i, _ in d[-3:])

    return p1, p2


if __name__ == "__main__":
    print("sample: ", day01("sample"))
    print("actual: ", day01("actual"))
