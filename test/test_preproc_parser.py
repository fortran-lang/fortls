from __future__ import annotations

from fortls.parsers.internal.parser import preprocess_file


def test_pp_leading_spaces():
    lines = [
        " #define LEADING_SPACES_INDENT 1",
        "  #   define LEADING_SPACES_INDENT2",
        "    #    define FILE_ENCODING ,encoding='UTF-8'",
        "program pp_intentation",
        "  implicit none",
        "  print*, LEADING_SPACES_INDENT",
        "  open(unit=1,file='somefile.txt' FILE_ENCODING)",
        "end program pp_intentation",
    ]
    _, _, _, defs = preprocess_file(lines)
    ref = {
        "LEADING_SPACES_INDENT": "1",
        "LEADING_SPACES_INDENT2": "True",
        "FILE_ENCODING": ",encoding='UTF-8'",
    }
    assert defs == ref


def test_pp_macro_expansion():
    lines = [
        "# define WRAP(PROCEDURE) PROCEDURE , wrap_/**/PROCEDURE",
        "generic, public :: set => WRAP(abc)",
        "procedure :: WRAP(abc)",
    ]
    ref = [
        "# define WRAP(PROCEDURE) PROCEDURE , wrap_/**/PROCEDURE",
        "generic, public :: set => abc , wrap_/**/abc",
        "procedure :: abc , wrap_/**/abc",
    ]
    output, _, _, _ = preprocess_file(lines)
    assert output == ref


def test_pp_function_macro_argument_boundaries():
    lines = [
        "#define F(x) f_x(x)",
        "#define ADD(a,b) (a + b)",
        "i = F(1) + F(2)",
        "j = F(1)(2)",
        "k = ADD(g(1, 2),h(p(3), 4))",
    ]
    output, _, _, _ = preprocess_file(lines)
    assert output[2:] == [
        "i = f_x(1) + f_x(2)",
        "j = f_x(1)(2)",
        "k = (g(1, 2) + h(p(3), 4))",
    ]


def test_pp_function_macro_token_pasting():
    lines = [
        "#define PREFIX(name) lib_##name",
        "#define JOIN(a,b) a ## _ ## b",
        "USE mod, ONLY : PREFIX(init), PREFIX(finalize)",
        "SUBROUTINE PREFIX(init)()",
        "CALL JOIN(foo,bar)()",
    ]
    output, _, _, _ = preprocess_file(lines)
    assert output[2:] == [
        "USE mod, ONLY : lib_init, lib_finalize",
        "SUBROUTINE lib_init()",
        "CALL foo_bar()",
    ]
