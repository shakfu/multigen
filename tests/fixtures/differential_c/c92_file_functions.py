"""C92: reading numbers and lines from files inside functions, with early returns inside with."""


def read_numbers(path: str) -> list[int]:
    out: list[int] = []
    with open(path) as f:
        text: str = f.read()
    parts: list[str] = text.split()
    for part in parts:
        out.append(int(part))
    return out


def first_line_upper(path: str) -> str:
    with open(path) as f:
        line: str = f.readline()
        if line == "":
            return "<empty>"
        return line.strip().upper()


def main() -> int:
    with open("g2_tmp.txt", "w") as f:
        for i in range(5):
            f.write(str(i * i) + " ")
        f.write("\n")
    nums: list[int] = read_numbers("g2_tmp.txt")
    print(len(nums), sum(nums), nums[4])
    print(first_line_upper("g2_tmp.txt"))
    with open("g2_tmp.txt", "w") as f:
        f.write("")
    print(first_line_upper("g2_tmp.txt"))
    return 0


if __name__ == "__main__":
    main()
