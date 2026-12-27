"""C440: match at module level: break, continue, a guard that changes the subject, captures read later."""

total = 0


def bump() -> bool:
    global total
    total += 1
    return False


for i in range(6):
    match i:
        case 0:
            continue
        case 4:
            break
        case n if n % 2 == 1:
            total += n
            print("odd", n)
        case n:
            print("even", n)
print(n, total)
match total:
    case t if bump():
        print("no")
    case 5:
        print("five", t, total)
    case _:
        print("other")
names = ["ada", "bob"]
match names:
    case [first, last]:
        print(first, last)
match 3:
    case 1:
        print("one")
    case k if k > 5:
        print("big")
print(k)


def order(xs: list[int]) -> int:
    n = 7
    for x in xs:
        match x:
            case n if n > 100:
                return n
            case 1:
                match n:
                    case 1:
                        print("inner")
                    case _:
                        print("no")
    return n


print(order([5, 1, 3]), order([1, 200]), order([]))
