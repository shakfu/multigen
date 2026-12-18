"""C88: algorithms mixing features: primes, a histogram from split(), matrix product, binary search, return from a loop inside try, Caesar shift."""


def primes(n: int) -> list[int]:
    out: list[int] = []
    for k in range(2, n):
        is_p: bool = True
        d: int = 2
        while d * d <= k:
            if k % d == 0:
                is_p = False
                break
            d += 1
        if is_p:
            out.append(k)
    return out


def histogram(words: list[str]) -> dict[str, int]:
    h: dict[str, int] = {}
    for w in words:
        if w in h:
            h[w] = h[w] + 1
        else:
            h[w] = 1
    return h


def matmul(a: list[list[int]], b: list[list[int]]) -> list[list[int]]:
    n: int = len(a)
    out: list[list[int]] = []
    for i in range(n):
        row: list[int] = []
        for j in range(n):
            s: int = 0
            for k in range(n):
                s += a[i][k] * b[k][j]
            row.append(s)
        out.append(row)
    return out


def binary_search(xs: list[int], target: int) -> int:
    lo: int = 0
    hi: int = len(xs) - 1
    while lo <= hi:
        mid: int = (lo + hi) // 2
        if xs[mid] == target:
            return mid
        elif xs[mid] < target:
            lo = mid + 1
        else:
            hi = mid - 1
    return -1


def first_negative(xs: list[int]) -> int:
    for i in range(len(xs)):
        try:
            if xs[i] < 0:
                return i
        except IndexError:
            return -2
    return -1


def caesar(s: str, k: int) -> str:
    out: str = ""
    for ch in s:
        if "a" <= ch and ch <= "z":
            out += chr((ord(ch) - ord("a") + k) % 26 + ord("a"))
        else:
            out += ch
    return out


def main() -> int:
    ps: list[int] = primes(30)
    print(len(ps), ps[0], ps[len(ps) - 1], sum(ps))
    h: dict[str, int] = histogram("the cat the dog the end".split())
    for k, v in h.items():
        print(k, v)
    a: list[list[int]] = [[1, 2], [3, 4]]
    m: list[list[int]] = matmul(a, a)
    print(m[0][0], m[0][1], m[1][0], m[1][1])
    print(binary_search(ps, 13), binary_search(ps, 4))
    print(first_negative([3, 1, -2, 5]), first_negative([1]))
    print(caesar("hello, world", 3), caesar(caesar("abc", 5), 21))
    return 0


if __name__ == "__main__":
    main()
