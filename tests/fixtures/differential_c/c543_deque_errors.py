from collections import deque


def main() -> None:
    d: deque[int] = deque()
    for f in range(4):
        try:
            if f == 0:
                d.pop()
            elif f == 1:
                d.popleft()
            elif f == 2:
                print(d[0])
            else:
                d.remove(3)
        except IndexError as e:
            print(f, e)
        except ValueError:
            print(f, "absent")
    d.extend([1, 2, 3])
    try:
        for x in d:
            print(x)
            if x == 2:
                d.append(4)
    except RuntimeError as e:
        print(e)
    for x in d:
        if x == 2:
            d.append(9)
            break
    else:
        print("no")
    try:
        for x in d:
            if x == 9:
                d.pop()
    except RuntimeError as e:
        print(e)
    try:
        deque([1], maxlen=-1)
    except ValueError as e:
        print(e)
    print(d.popleft())
    d[7] = 1


if __name__ == "__main__":
    main()
