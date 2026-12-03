def day03(file_type):
    with open(f"inputs/{file_type}/03.txt") as f:
        input = parse_input(f.read().strip())

    p1 = part1(input)
    p2 = part2(input)

    return p1, p2


def parse_input(input):
    return [[v == "#" for v in row] for row in input.split("\n")]


def part1(input):
    height = len(input)
    width = len(input[1])

    acc = 0
    for r1 in range(height - 1):
        for c1 in range(width - 1):
            r2 = r1 + 1
            c2 = c1 + 1
            while r2 < height and c2 < width:
                acc += all(input[r][c] for r in [r1, r2] for c in [c1, c2])
                r2 += 1
                c2 += 1
    return acc


def part2(input):
    height = len(input)
    width = len(input[1])

    acc = 0
    for r1 in range(height - 1):
        for c1 in range(width):
            for x in range(1, height):
                for y in range(x):
                    points = [
                        (r1, c1),
                        (r1 + y, c1 + x - y),
                        (r1 + x - y, c1 - y),
                        (r1 + x, c1 + x - 2 * y),
                    ]

                    acc += all(
                        0 <= r < height and 0 <= c < width and input[r][c]
                        for r, c in points
                    )
    return acc


if __name__ == "__main__":
    print("sample: ", day03("sample"))
    print("actual: ", day03("actual"))
