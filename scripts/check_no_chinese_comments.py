# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
# SPDX-License-Identifier: MulanPSL-2.0

"""Reject Han characters in C++ and Scala comment nodes."""

import re
import sys
from pathlib import Path

import tree_sitter_cpp
import tree_sitter_scala
from tree_sitter import Language, Parser


HAN_CHARACTER = re.compile(
    "[\u3400-\u4dbf\u4e00-\u9fff\uf900-\ufaff"
    "\U00020000-\U0002FA1F\U00030000-\U000323AF]"
)
COMMENT_NODE_TYPES = {"block_comment", "comment"}
PARSERS = {
    "cpp": Parser(Language(tree_sitter_cpp.language())),
    "scala": Parser(Language(tree_sitter_scala.language())),
}
LANGUAGE_BY_SUFFIX = {
    ".cc": "cpp",
    ".cpp": "cpp",
    ".cxx": "cpp",
    ".h": "cpp",
    ".hh": "cpp",
    ".hpp": "cpp",
    ".hxx": "cpp",
    ".mill": "scala",
    ".scala": "scala",
    ".sc": "scala",
}


def find_chinese_comment_lines(source: bytes, language: str) -> list[int]:
    tree = PARSERS[language].parse(source)
    comment_lines = []
    pending = [tree.root_node]

    while pending:
        node = pending.pop()
        if node.type in COMMENT_NODE_TYPES:
            comment = source[node.start_byte:node.end_byte].decode("utf-8")
            match = HAN_CHARACTER.search(comment)
            if match is not None:
                line = node.start_point.row + 1 + comment[:match.start()].count("\n")
                comment_lines.append(line)
            continue

        pending.extend(node.children)

    return sorted(set(comment_lines))


def check_file(path: Path) -> list[str]:
    language = LANGUAGE_BY_SUFFIX[path.suffix]
    try:
        source = path.read_bytes()
        source.decode("utf-8")
    except (OSError, UnicodeError) as error:
        return [f"{path}: cannot read UTF-8 source file: {error}"]

    return [
        f"{path}:{line}: Chinese characters are not allowed in comments"
        for line in find_chinese_comment_lines(source, language)
    ]


def main() -> int:
    errors = []
    for filename in sys.argv[1:]:
        path = Path(filename)
        if path.is_file() and path.suffix in LANGUAGE_BY_SUFFIX:
            errors.extend(check_file(path))

    for error in errors:
        print(error, file=sys.stderr)
    return 1 if errors else 0


if __name__ == "__main__":
    raise SystemExit(main())
