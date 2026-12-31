from __future__ import annotations

import re

import pytest

from fortls.langserver import is_keyword_arg_name


@pytest.mark.parametrize(
    "line, token, expected",
    [
        ("call foo(n=n)", "n", [True, False]),
        ("inquire(file='x', size=size)", "size", [True, False]),
        ("call foo(str='(', n=n)", "n", [True, False]),
        ("print *, (a(i), i=1, 3)", "i", [False, False]),
        ("print *, [(i, i=1, 3)]", "i", [False, False]),
        ("if (n == n) then", "n", [False, False]),
        ("do concurrent (i=1:3)", "i", [False]),
        ("forall (i=1:3) a(i) = i", "i", [False, False, False]),
        ("parameter (x=1)", "x", [False]),
        ("data (a(i), i=1,n) /1/", "i", [False, False]),
        ("character(len=len)", "len", [True, False]),
        ("x = forall(i=1)", "i", [True]),
    ],
)
def test_is_keyword_arg_name(line: str, token: str, expected: list[bool]):
    matches = list(re.finditer(rf"\b{re.escape(token)}\b", line))
    assert len(matches) == len(expected)
    for match, exp in zip(matches, expected):
        assert is_keyword_arg_name(line, match.start(), match.end()) is exp
