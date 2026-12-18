"""C23: upper() and lower() use CPython's full Unicode case mapping.

They mapped ASCII only, so "é" stayed lower case and "ß" did not expand to "SS".
"""


def main() -> int:
    s: str = "Héllo Wörld straße ﬃ İ"
    print(s.upper())
    print(s.lower())
    print("ΟΔΥΣΣΕΥΣ".lower(), "ΑΣ ΑΣ.".lower(), "Σ".lower(), "Α'Σ'".lower())
    print(len("ß".upper()), "ǅ".upper(), "ǅ".lower())
    return 0


if __name__ == "__main__":
    main()
