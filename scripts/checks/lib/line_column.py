"""The expected LINE:COL of a byte offset in a file, computed apart from the compiler.

Lines end at CRLF, CR or LF; columns count bytes; both are 1-based
(docs/decisions.md#foundation-q10). Usage: line_column.py FILE OFFSET
"""
import re
import sys
from pathlib import Path


def line_column(data, offset):
    lines = re.split(rb"\r\n|\r|\n", data[:offset])
    return f"{len(lines)}:{len(lines[-1]) + 1}"


if __name__ == "__main__":
    print(line_column(Path(sys.argv[1]).read_bytes(), int(sys.argv[2])))
