"""C453: input() with prompts, bad numbers and the end of the input."""


def main() -> None:
    name = input("name? ")
    n = int(input())
    print(name, n)
    total: int = 0
    while True:
        try:
            total += int(input(f"n{n}> "))
        except EOFError as e:
            print()
            print("end", e)
            break
        except ValueError as e:
            print("bad", e)
    print(total)


main()
