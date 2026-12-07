# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
# SPDX-License-Identifier: MulanPSL-2.0

"""Reject Han characters in C++ and Scala comments."""

import re
import sys
from pathlib import Path


HAN_CHARACTER = re.compile(
    "[\u3400-\u4dbf\u4e00-\u9fff\uf900-\ufaff"
    "\U00020000-\U0002FA1F\U00030000-\U000323AF]"
)
CPP_RAW_STRING_START = re.compile(r'(?:u8|u|U|L)?R"([^ \t\r\n()\\]{0,16})\(')
SCALA_EXTENSIONS = {".scala", ".sc", ".mill"}


def skip_quoted_string(source: str, start: int, quote: str) -> int:
    index = start + 1
    while index < len(source):
        if source[index] == "\\":
            index += 2
        elif source[index] == quote:
            return index + 1
        else:
            index += 1
    return index


def skip_triple_quoted_string(source: str, start: int) -> int:
    end = source.find('"""', start + 3)
    return len(source) if end < 0 else end + 3


def find_chinese_comment_lines(source: str, scala: bool) -> list[int]:
    comment_lines = []
    index = 0
    line = 1

    while index < len(source):
        if not scala:
            raw_string = CPP_RAW_STRING_START.match(source, index)
            if raw_string is not None:
                terminator = ")" + raw_string.group(1) + '"'
                end = source.find(terminator, raw_string.end())
                index = len(source) if end < 0 else end + len(terminator)
                line += source[raw_string.start():index].count("\n")
                continue

        if scala and source.startswith('"""', index):
            end = skip_triple_quoted_string(source, index)
            line += source[index:end].count("\n")
            index = end
            continue

        if source.startswith("//", index):
            end = source.find("\n", index + 2)
            end = len(source) if end < 0 else end

            if not scala:
                while end < len(source) and end > index and source[end - 1] == "\\":
                    next_end = source.find("\n", end + 1)
                    end = len(source) if next_end < 0 else next_end

            comment = source[index:end]
            match = HAN_CHARACTER.search(comment)
            if match is not None:
                comment_lines.append(line + comment[:match.start()].count("\n"))

            line += comment.count("\n")
            index = end
            continue

        if source.startswith("/*", index):
            start = index
            depth = 1
            index += 2

            while index < len(source) and depth:
                if scala and source.startswith("/*", index):
                    depth += 1
                    index += 2
                elif source.startswith("*/", index):
                    depth -= 1
                    index += 2
                else:
                    index += 1

            comment = source[start:index]
            match = HAN_CHARACTER.search(comment)
            if match is not None:
                comment_lines.append(line + comment[:match.start()].count("\n"))

            line += comment.count("\n")
            continue

        if source[index] == '"' or (not scala and source[index] == "'"):
            end = skip_quoted_string(source, index, source[index])
            line += source[index:end].count("\n")
            index = end
            continue

        if source[index] == "\n":
            line += 1
        index += 1

    return comment_lines


def check_file(path: Path) -> list[str]:
    scala = path.suffix in SCALA_EXTENSIONS
    try:
        source = path.read_text(encoding="utf-8")
    except (OSError, UnicodeError) as error:
        return [f"{path}: cannot read source file: {error}"]

    return [
        f"{path}:{line}: Chinese characters are not allowed in comments"
        for line in find_chinese_comment_lines(source, scala)
    ]


def main() -> int:
    errors = []
    for filename in sys.argv[1:]:
        path = Path(filename)
        if path.is_file():
            errors.extend(check_file(path))

    for error in errors:
        print(error, file=sys.stderr)
    return 1 if errors else 0


if __name__ == "__main__":
    raise SystemExit(main())
