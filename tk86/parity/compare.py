#!/usr/bin/env python3
"""Compare candidate requested geometry and RGB P6 images to Tk references."""
import argparse
from pathlib import Path
import sys


def read_geometry(path):
    result = {}
    for line in path.read_text(encoding="ascii").splitlines():
        name, width, height = line.split()
        if name in result:
            raise ValueError(f"{path}: duplicate geometry for {name}")
        size = int(width), int(height)
        if min(size) <= 0:
            raise ValueError(f"{path}: invalid geometry for {name}")
        result[name] = size
    return result


def read_ppm(path):
    data = path.read_bytes()
    index = 0

    def token():
        nonlocal index
        while index < len(data):
            if data[index] in b" \t\r\n\v\f":
                index += 1
            elif data[index] == 35:
                end = data.find(b"\n", index)
                if end < 0:
                    raise ValueError(f"{path}: incomplete PPM comment")
                index = end + 1
            else:
                break
        start = index
        while index < len(data) and data[index] not in b" \t\r\n\v\f#":
            index += 1
        if start == index:
            raise ValueError(f"{path}: incomplete PPM header")
        return data[start:index]

    if token() != b"P6":
        raise ValueError(f"{path}: expected P6 PPM")
    width, height, maximum = int(token()), int(token()), int(token())
    if width <= 0 or height <= 0 or maximum != 255:
        raise ValueError(f"{path}: expected positive dimensions and maxval 255")
    if index >= len(data) or data[index] not in b" \t\r\n\v\f":
        raise ValueError(f"{path}: missing PPM data separator")
    # The header ends after one whitespace character; the first pixel may itself
    # be whitespace or '#', so it must never be skipped as header text.
    index += 1
    pixels = data[index:]
    if len(pixels) != width * height * 3:
        raise ValueError(f"{path}: wrong PPM payload length")
    return (width, height), pixels


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("reference", type=Path)
    parser.add_argument("candidate", type=Path)
    args = parser.parse_args()
    records = [line.split() for line in (args.reference / "manifest.txt").read_text(encoding="ascii").splitlines()]
    if any(len(record) != 8 for record in records):
        raise ValueError("reference manifest must contain eight fields per line")
    names = [record[0] for record in records]
    if not names or len(names) != len(set(names)):
        raise ValueError("reference manifest is empty or contains duplicate names")
    reference_geometry = read_geometry(args.reference / "geometry.txt")
    candidate_geometry = read_geometry(args.candidate / "geometry.txt")
    if set(reference_geometry) != set(names) or set(candidate_geometry) != set(names):
        raise ValueError("geometry file names must exactly match the reference manifest")
    failures = 0
    for name in names:
        expected = reference_geometry[name]
        actual = candidate_geometry[name]
        if actual != expected:
            print(f"{name}: requested size {actual[0]}x{actual[1]}, expected {expected[0]}x{expected[1]}")
            failures += 1
        ref_size, ref = read_ppm(args.reference / f"{name}.ppm")
        got_size, got = read_ppm(args.candidate / f"{name}.ppm")
        if ref_size != expected:
            raise ValueError(f"{name}: reference image dimensions differ from requested geometry")
        if got_size != actual:
            print(f"{name}: candidate image dimensions {got_size} differ from its requested size {actual}")
            failures += 1
        if got_size != ref_size:
            print(f"{name}: image dimensions {got_size}, expected {ref_size}")
            failures += 1
            continue
        different = sum(ref[i:i + 3] != got[i:i + 3] for i in range(0, len(ref), 3))
        if different:
            print(f"{name}: {different} differing pixels")
            failures += 1
    if failures:
        print(f"parity failed: {failures} differences")
        return 1
    print(f"parity passed: {len(names)} fixtures, requested sizes and every pixel match")
    return 0


if __name__ == "__main__":
    try:
        sys.exit(main())
    except (OSError, ValueError) as exc:
        print(f"parity comparison failed: {exc}", file=sys.stderr)
        sys.exit(1)
