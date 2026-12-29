#!/usr/bin/env python3
"""
SunSpec Ada Code Generator

Generates Ada register offset constants from official SunSpec JSON models.
Source: https://github.com/sunspec/models

Usage:
    python sunspec_codegen.py <model_id> [model_id ...]
    python sunspec_codegen.py --validate <model_id> [--strict-names] <ada_file>
    python sunspec_codegen.py 203      # Generate Model 203 (3-phase meter)
    python sunspec_codegen.py 101 103  # Generate Models 101 and 103

Output is written to stdout as Ada code.
"""

import json
import re
import sys
import urllib.error
import urllib.request
from typing import Any

SUNSPEC_BASE_URL = "https://raw.githubusercontent.com/sunspec/models/master/json"


def fetch_model(model_id: int) -> dict[str, Any]:
    """Fetch SunSpec model JSON from GitHub."""
    url = f"{SUNSPEC_BASE_URL}/model_{model_id}.json"
    try:
        with urllib.request.urlopen(url, timeout=10) as response:
            return json.loads(response.read().decode("utf-8"))
    except urllib.error.HTTPError as e:
        print(f"-- HTTP error fetching model {model_id}: {e.code} {e.reason}", file=sys.stderr)
        sys.exit(1)
    except urllib.error.URLError as e:
        print(f"-- Network error fetching model {model_id}: {e.reason}", file=sys.stderr)
        sys.exit(1)
    except json.JSONDecodeError as e:
        print(f"-- JSON parse error for model {model_id}: {e}", file=sys.stderr)
        sys.exit(1)
    except TimeoutError:
        print(f"-- Timeout fetching model {model_id}", file=sys.stderr)
        sys.exit(1)


def ada_name(name: str) -> str:
    """Convert SunSpec name to a valid Ada constant name."""
    sanitized = re.sub(r"[^A-Za-z0-9_]", "_", name)
    sanitized = re.sub(r"_+", "_", sanitized).strip("_")
    if not sanitized:
        sanitized = "Unknown"
    return "Reg_" + sanitized


def ada_type_comment(point: dict[str, Any]) -> str:
    """Generate Ada comment describing the point type."""
    ptype = point.get("type", "unknown")
    size = point.get("size", 1)
    units = point.get("units", "")
    sf = point.get("sf", "")
    mandatory = "M" if point.get("mandatory") == "M" else ""

    parts = [ptype]
    if size > 1:
        parts.append(f"size={size}")
    if units:
        parts.append(units)
    if sf:
        parts.append(f"SF={sf}")
    if mandatory:
        parts.append("mandatory")

    return "  --  " + ", ".join(parts)


def _collect_group_points(
    group: dict[str, Any], offset: int = 0
) -> tuple[list[tuple[int, dict[str, Any]]], int]:
    """Collect (offset, point) entries from a group and fixed nested groups."""
    collected: list[tuple[int, dict[str, Any]]] = []
    cur = offset

    for point in group.get("points", []):
        size = int(point.get("size", 1))
        collected.append((cur, point))
        cur += size

    for sub in group.get("groups", []):
        count = sub.get("count", 1)
        if isinstance(count, int) and count >= 1:
            for _ in range(count):
                sub_points, cur = _collect_group_points(sub, cur)
                collected.extend(sub_points)
        else:
            # Variable-length repeating group: skip fixed offset calculation
            break

    return collected, cur


def _strip_ada_comments(content: str) -> str:
    """Remove Ada line comments (-- to end of line)."""
    return re.sub(r"--[^\n]*", "", content)


def generate_ada_constants(model: dict[str, Any]) -> str:
    """Generate Ada constant declarations from SunSpec model."""
    model_id = model.get("id", 0)
    group = model.get("group", {})
    group_name = group.get("name", f"model_{model_id}")
    label = group.get("label", group_name)

    collected, total_size = _collect_group_points(group, 0)

    lines = []
    lines.append(f"   --  SunSpec Model {model_id}: {label}")
    lines.append(f"   --  Generated from: {SUNSPEC_BASE_URL}/model_{model_id}.json")
    lines.append(f"   --  Total registers: {total_size} (header: 2, data: {total_size - 2})")
    lines.append("")

    for offset, point in collected:
        name = point.get("name", "")
        if name in ("ID", "L"):
            continue
        const_name = ada_name(name)
        type_comment = ada_type_comment(point)
        padded_name = const_name.ljust(24)
        lines.append(f"   {padded_name}: constant := {offset};{type_comment}")

    return "\n".join(lines)


def validate_against_file(
    model: dict[str, Any], ada_file: str, strict_names: bool = False
) -> tuple[list[str], list[str]]:
    """Validate Ada register offset constants against official SunSpec JSON.

    Returns (errors, warnings) where:
    - errors: Offsets or (name, offset) pairs in Ada file that disagree with JSON
    - warnings: Offsets in JSON not present in Ada file (optional fields)
    """
    errors: list[str] = []
    warnings: list[str] = []
    group = model.get("group", {})
    collected, _ = _collect_group_points(group, 0)

    try:
        with open(ada_file, "r", encoding="utf-8") as f:
            ada_content = _strip_ada_comments(f.read())
    except FileNotFoundError:
        return [f"File not found: {ada_file}"], []

    expected_offsets: dict[int, str] = {}
    expected_by_name: dict[str, int] = {}
    for offset, point in collected:
        name = point.get("name", "")
        if name not in ("ID", "L"):
            expected_offsets[offset] = name
            expected_by_name[name.lower()] = offset

    # Validate all Reg_* constant declarations (comments already stripped)
    seen_offsets: set[int] = set()
    for match in re.finditer(r"\b(Reg_\w+)\s*:\s*constant\s*:=\s*(\d+)\s*;", ada_content):
        const_name = match.group(1)
        ada_offset = int(match.group(2))
        seen_offsets.add(ada_offset)

        if ada_offset not in expected_offsets:
            errors.append(f"{const_name} offset {ada_offset} not in SunSpec JSON")
            continue

        expected_name = expected_offsets[ada_offset]
        # Strip Reg_ and optional model-number prefix (e.g. Reg_701_W -> W)
        short_name = re.sub(r"^Reg_(?:\d+_)?", "", const_name)
        short_lower = short_name.lower()

        if strict_names:
            if short_lower != expected_name.lower():
                errors.append(
                    f"{const_name} at offset {ada_offset}: expected '{expected_name}'"
                )
        else:
            # Even in non-strict mode, flag names that exist in the JSON at a different offset
            if short_lower in expected_by_name and expected_by_name[short_lower] != ada_offset:
                errors.append(
                    f"{const_name} at offset {ada_offset}: SunSpec point '{short_name}' "
                    f"is at offset {expected_by_name[short_lower]}"
                )

    for exp_offset, name in expected_offsets.items():
        if exp_offset not in seen_offsets:
            warnings.append(f"Offset {exp_offset} ({name}) not implemented")

    return errors, warnings


def main() -> None:
    if len(sys.argv) < 2:
        print(__doc__)
        sys.exit(1)

    if sys.argv[1] == "--validate":
        args = sys.argv[2:]
        strict_names = False
        if "--strict-names" in args:
            strict_names = True
            args = [a for a in args if a != "--strict-names"]

        if len(args) < 2:
            print("Usage: sunspec_codegen.py --validate <model_id> [--strict-names] <ada_file>")
            sys.exit(1)

        try:
            model_id = int(args[0])
        except ValueError:
            print(f"ERROR: Invalid model ID '{args[0]}'", file=sys.stderr)
            sys.exit(1)

        ada_file = args[1]
        model = fetch_model(model_id)
        errors, warnings = validate_against_file(model, ada_file, strict_names=strict_names)
        if errors:
            print(f"Validation FAILED for model {model_id}:")
            for e in errors:
                print(f"  ERROR: {e}")
            sys.exit(1)
        else:
            mode = "strict-names" if strict_names else "offsets"
            print(f"Validation OK: Model {model_id} ({mode}) matches SunSpec JSON")
            if warnings:
                print(f"  ({len(warnings)} optional fields not implemented)")
            sys.exit(0)

    print("--  SunSpec Register Offsets - Auto-generated")
    print("--  Do not edit manually - regenerate from JSON source")
    print("")

    for arg in sys.argv[1:]:
        try:
            model_id = int(arg)
        except ValueError:
            print(f"-- Invalid model ID: {arg}", file=sys.stderr)
            continue

        model = fetch_model(model_id)
        ada_code = generate_ada_constants(model)
        print(ada_code)
        print("")


if __name__ == "__main__":
    main()
