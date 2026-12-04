def day04(file_type):
    with open(f"inputs/{file_type}/04.txt") as f:
        input = f.read().strip().split("\n")

    p1 = part1(input)
    p2 = part2(input)

    return p1, p2


def instructions(barcode):
    for j in range(1, len(barcode) + 1):
        # split the string into chunks where we take every jth item, so
        # abcabc 2 => acb bac cb
        # abcabc 3 => aa bb cc
        # we can then ask if all of the items in a chunk are the same, ignoring
        # '?'
        if all(
            len(set(chars) - {"?"}) <= 1 for chars in (barcode[i::j] for i in range(j))
        ):
            break
    return j


def part1(input):
    return sum(map(instructions, input))


def part2(input):
    return instructions("".join(input))


if __name__ == "__main__":
    print("sample: ", day04("sample"))
    print("actual: ", day04("actual"))
