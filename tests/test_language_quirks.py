"""
Tests for specific aspects of certain language implementations.
"""

import html
import itertools
import shutil
import subprocess
import sys
from decimal import Decimal
from pathlib import Path

import pytest

from tested.configs import create_bundle
from tested.datatypes import (
    AdvancedSequenceTypes,
    BasicBooleanTypes,
    BasicNumericTypes,
    BasicObjectTypes,
    BasicSequenceTypes,
    BasicStringTypes,
)
from tested.descriptions.renderer import render_one_statement
from tested.dsl import parse_string
from tested.languages import language_class
from tested.languages.c.generators import convert_value as c_convert_value
from tested.languages.cpp.generators import CPPGenerator
from tested.languages.generation import generate_statement, get_readable_input
from tested.languages.haskell import config as haskell_config
from tested.languages.java.generators import convert_value as java_convert_value
from tested.languages.preparation import prepare_assignment, prepare_expression
from tested.languages.python.generators import convert_statement
from tested.languages.utils import haskell_add_module_header
from tested.serialisation import (
    Assignment,
    BooleanType,
    Expression,
    FunctionCall,
    FunctionType,
    NumberType,
    ObjectKeyValuePair,
    ObjectType,
    SequenceType,
    StringType,
)
from tested.testsuite import LanguageLiterals, Suite, SupportedLanguage, Testcase
from tests.manual_utils import assert_valid_output, configuration, execute_config


@pytest.mark.csharp
def test_csharp_14_field_keyword(tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig, "echo-function", "csharp", tmp_path, "one.tson", "csharp-14"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.csharp
def test_csharp_nested_tuples(tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig, "csharp-tuples", "csharp", tmp_path, "plan.yaml", "correct"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"] * 5


@pytest.mark.kotlin
def test_kotlin_package_submission_has_compilation_message(
    tmp_path: Path, pytestconfig: pytest.Config
):
    source = tmp_path / "submission.kt"
    source.write_text("package foo\n\nfun echo(content: Any?): Any? = content\n")
    conf = configuration(
        pytestconfig,
        "echo-function",
        "kotlin",
        tmp_path,
        "one.tson",
        options={"source": source},
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["compilation error"]
    descriptions = [
        m["message"]["description"] for m in updates.find_all("append-message")
    ]
    assert any("unresolved reference 'echo'" in html.unescape(d) for d in descriptions)


@pytest.mark.parametrize(
    ("language", "expected"),
    [
        pytest.param("typescript", ["correct"], marks=pytest.mark.typescript),
        pytest.param("java", ["compilation error"], marks=pytest.mark.java),
        pytest.param("kotlin", ["compilation error"], marks=pytest.mark.kotlin),
        pytest.param("csharp", ["compilation error"], marks=pytest.mark.csharp),
    ],
)
def test_bare_list_type_hint(
    language: str, expected: list[str], tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig, "annotated-list", language, tmp_path, "plan.yaml", "correct"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == expected


@pytest.mark.c
def test_c_pointer_char_return(tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig,
        "echo-function",
        "c",
        tmp_path,
        "one.tson",
        "wrong-signature",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["wrong"]


@pytest.mark.c
@pytest.mark.parametrize("submission", ["libm", "posix", "mathconst"])
def test_c_libm_and_glibc_declarations(
    submission: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(pytestconfig, "echo", "c", tmp_path, "one.tson", submission)
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.c
def test_c_compilation_error_message_with_dots(
    tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo",
        "c",
        tmp_path,
        "one.tson",
        "compile-error-dots",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["compilation error", "wrong"]
    messages = [
        m if isinstance(m, str) else m["description"]
        for m in (x["message"] for x in updates.find_all("append-message"))
    ]
    assert any("expected declaration specifiers" in m for m in messages)


@pytest.mark.cpp
def test_cpp_error_outside_submission_has_message(
    tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(pytestconfig, "echo", "cpp", tmp_path, "one.tson", "no-main")
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["compilation error", "wrong"]
    messages = [m["message"] for m in updates.find_all("append-message")]
    descriptions = [m["description"] for m in messages if isinstance(m, dict)]
    assert any("error:" in d for d in descriptions)
    assert "<div class='code'></div>" not in descriptions


@pytest.mark.cpp
def test_cpp_negative_char_return(tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig,
        "echo-function",
        "cpp",
        tmp_path,
        "one.tson",
        "wrong-signature",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["wrong"]


@pytest.mark.parametrize("submission", ["no-return", "no-return-void"])
@pytest.mark.parametrize("language", ["c", "cpp"])
def test_c_cpp_main_without_return(
    language: str, submission: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig, "echo", language, tmp_path, "one-exit-code.yaml", submission
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.cpp
def test_cpp_function_try_block_main_without_return(
    tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig, "echo", "cpp", tmp_path, "one-exit-code.yaml", "no-return-try"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.parametrize(
    "submission",
    [
        "main-in-comment",
        "main-const-argc",
        "main-comment-before-brace",
        "main-prototype",
        "main-prototype-args",
        "main-ifdef",
        "main-end-macro",
        "void-main",
    ],
)
@pytest.mark.parametrize("language", ["c", "cpp"])
def test_c_cpp_main_forms(
    language: str, submission: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig, "echo", language, tmp_path, "one-exit-code.yaml", submission
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.cpp
def test_cpp_main_trailing_return_type(tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig,
        "echo",
        "cpp",
        tmp_path,
        "one-exit-code.yaml",
        "main-trailing-return",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.cpp
def test_cpp_function_assignment():
    statement_string = "test: string = foo()"
    cpp = language_class("cpp")()
    result = cpp.generate_statement(parse_string(statement_string))

    assert result == "std::string test = foo()"


@pytest.mark.cpp
def test_cpp_complex_function_assignment():
    statement_string = 'test = { "a": foo() }'
    cpp = language_class("cpp")()
    result = cpp.generate_statement(parse_string(statement_string))

    assert result == 'std::map<std::string, std::any> test = {{"a", foo()}}'


@pytest.mark.cpp
def test_cpp_types_get_cast_within_functions():
    statement_string = 'test: string = foo(1, "2", [3, 4], (5, 6), {7: 8})'
    cpp = language_class("cpp")()
    result = cpp.generate_statement(parse_string(statement_string))

    int_p = "std::intmax_t(1)"
    str_p = 'std::string("2")'
    vec_p = "std::vector<std::intmax_t>({3, 4})"
    tuple_p = "std::tuple<std::intmax_t, std::intmax_t>({5, 6})"
    map_p = "std::map<std::intmax_t, std::intmax_t>({{7, 8}})"
    assert (
        result
        == f"std::string test = foo({int_p}, {str_p}, {vec_p}, {tuple_p}, {map_p})"
    )


@pytest.mark.cpp
def test_cpp_complex_type_assignment():
    statement_string = "test = {'1': [2 , (3, {4, 5})]}"
    cpp = language_class("cpp")()
    result = cpp.generate_statement(parse_string(statement_string))

    variant_types = [
        "std::intmax_t",
        "std::tuple<std::intmax_t, std::set<std::intmax_t>>",
    ]
    permutations = list(itertools.permutations(variant_types))
    valid_types = [
        f"std::map<std::string, std::vector<std::variant<{', '.join(perm)}>>>"
        for perm in permutations
    ]
    valid_value = '{{"1", {2, {3, {4, 5}}}}}'
    valid_results = [f"{tp1} test = {valid_value}" for tp1 in valid_types]

    assert result in valid_results


@pytest.mark.cpp
def test_cpp_static_functions():
    cpp = language_class("cpp")()
    object_function = "foo.bar()"
    result = cpp.generate_statement(parse_string(object_function))

    assert result == "foo.bar()"

    class_function = "Foo.bar()"
    result = cpp.generate_statement(parse_string(class_function))

    assert result == "Foo::bar()"

    unknown_function = "foo().bar()"
    result = cpp.generate_statement(parse_string(unknown_function))

    assert result == "(foo()).bar()"


@pytest.mark.cpp
def test_cpp_unknown_return_type_without_streamable_is_null(
    tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo-function",
        "cpp",
        tmp_path,
        "one.tson",
        "unknown-return-type-non-streamable",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["wrong"]
    received_data = updates.find_next("close-test")["generated"]
    assert received_data == "None"


@pytest.mark.cpp
@pytest.mark.parametrize("solution", ["crash", "hang"])
def test_cpp_results_survive_crash_and_timeout(
    solution: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "crash-after-result",
        "cpp",
        tmp_path,
        "suite.yaml",
        solution,
        # The linter is off in tests: the limit covers g++ and the run.
        {"time_limit": 10} if solution == "hang" else None,
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum()[0] == "correct"


@pytest.mark.typescript
def test_typescript_array_typing():
    statement_string = "test = ['test', True, 10, 10.1, None, {'wow': 10}]"
    ts = language_class("typescript")()
    result = ts.generate_statement(parse_string(statement_string))
    types = ["string", "boolean", "number", "object", "null"]
    permutations = list(itertools.permutations(types))
    valid_results = [
        f'let test : Array<{"|".join(perm)}> = ["test", true, 10, 10.1, null, new Map([["wow", 10]])]'
        for perm in permutations
    ]

    assert result in valid_results


@pytest.mark.typescript
def test_typescript_set_typing():
    statement_string = "test = {'test', True, 10, 10.1, None, {'wow': 10}}"
    ts = language_class("typescript")()
    result = ts.generate_statement(parse_string(statement_string))
    types = ["string", "boolean", "number", "object", "null"]
    permutations = list(itertools.permutations(types))
    valid_results = [
        f'let test : Set<{"|".join(perm)}> = new Set(["test", true, 10, 10.1, null, new Map([["wow", 10]])])'
        for perm in permutations
    ]

    assert result in valid_results


@pytest.mark.typescript
def test_typescript_function_call_typing():
    statement_string = "test = {'test', True, testing(10)}"
    ts = language_class("typescript")()
    result = ts.generate_statement(parse_string(statement_string))
    assert result == 'let test : Set<any> = new Set(["test", true, testing(10)])'

    statement_string = "test = ['test', True, testing(10)]"
    ts = language_class("typescript")()
    result = ts.generate_statement(parse_string(statement_string))
    assert result == 'let test : Array<any> = ["test", true, testing(10)]'


@pytest.mark.javascript
def test_javascript_vanilla_object(tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig,
        "echo-function",
        "javascript",
        tmp_path,
        "javascript-object.yaml",
        "javascript-object",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.typescript
def test_typescript_vanilla_object(tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig,
        "echo-function",
        "typescript",
        tmp_path,
        "typescript-object.yaml",
        "typescript-object",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.python
def test_python_input_prompt_is_ignored(tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig,
        "echo",
        "python",
        tmp_path,
        "one.tson",
        "input-prompt",
    )

    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.haskell
def test_haskell_function_arguments_without_brackets(
    tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(pytestconfig, "", "haskell", tmp_path)
    plan = Suite()
    bundle = create_bundle(conf, sys.stdout, plan)

    statement = FunctionCall(
        type=FunctionType.FUNCTION,
        name="test",
        namespace=None,
        arguments=[
            NumberType(type=BasicNumericTypes.REAL, data=5.5),
            NumberType(type=BasicNumericTypes.INTEGER, data=-5),
            StringType(type=BasicStringTypes.TEXT, data="hallo"),
            BooleanType(type=BasicBooleanTypes.BOOLEAN, data=True),
        ],
    )

    result = generate_statement(bundle, statement)
    assert result == 'test 5.5 (-5) "hallo" True'


@pytest.mark.haskell
def test_haskell_numbers_without_type_annotations(
    tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo-function",
        "haskell",
        tmp_path,
        "haskell-numbers.yaml",
        "correct",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"] * 3


@pytest.mark.haskell
def test_haskell_whole_real_stays_real(tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig,
        "echo-function",
        "haskell",
        tmp_path,
        "whole-real.json",
        "correct",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]
    testcase = updates.find_next("start-testcase")
    assert testcase["description"]["description"] == "echo 5.0"


@pytest.mark.haskell
def test_haskell_tuple_matches_mixed_expected_list(
    tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo-function",
        "haskell",
        tmp_path,
        "haskell-mixed-tuples.yaml",
        "correct-tuples",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"] * 2


HASKELL_COMMENT_BEFORE_PRAGMA = """\
-- Greeting program
{-# LANGUAGE LambdaCase #-}

main :: IO ()
main = mapM_ (\\case
    1 -> putStrLn "Hello"
    _ -> putStrLn "Other") [1 :: Int]
"""

HASKELL_MULTILINE_PRAGMA = """\
{-# LANGUAGE ScopedTypeVariables,
             TupleSections #-}

main :: IO ()
main = putStrLn "Hello"
"""

HASKELL_OWN_MAIN_HEADER = """\
module Main where

main :: IO ()
main = putStrLn "Hello"
"""

HASKELL_OWN_SUBMISSION_HEADER = HASKELL_OWN_MAIN_HEADER.replace("Main", "Submission")

HASKELL_ONLY_PRAGMA = "{-# LANGUAGE ScopedTypeVariables #-}"


@pytest.mark.parametrize(
    "contents, expected",
    [
        ("main = pure ()\n", "module M where\nmain = pure ()\n"),
        (
            "{-# LANGUAGE LambdaCase #-}\nmain = pure ()\n",
            "{-# LANGUAGE LambdaCase #-}\nmodule M where\nmain = pure ()\n",
        ),
        (
            HASKELL_COMMENT_BEFORE_PRAGMA,
            HASKELL_COMMENT_BEFORE_PRAGMA.replace(
                "LambdaCase #-}\n", "LambdaCase #-}\nmodule M where\n"
            ),
        ),
        (
            HASKELL_MULTILINE_PRAGMA,
            HASKELL_MULTILINE_PRAGMA.replace(
                "TupleSections #-}\n", "TupleSections #-}\nmodule M where\n"
            ),
        ),
        (HASKELL_ONLY_PRAGMA, HASKELL_ONLY_PRAGMA + "\nmodule M where"),
    ],
)
def test_haskell_module_header_is_added(contents: str, expected: str):
    assert haskell_add_module_header(contents, "M") == (expected, True)


@pytest.mark.parametrize(
    "contents, expected",
    [
        (HASKELL_OWN_MAIN_HEADER, HASKELL_OWN_MAIN_HEADER.replace("Main", "M")),
        (
            "{- note -}\n-- more\nmodule Foo.Bar (main) where\n",
            "{- note -}\n-- more\nmodule M (main) where\n",
        ),
        (
            "module\n  Main where\n\nmain = pure ()\n",
            "module\n  M where\n\nmain = pure ()\n",
        ),
    ],
)
def test_haskell_module_header_is_renamed(contents: str, expected: str):
    assert haskell_add_module_header(contents, "M") == (expected, False)


@pytest.mark.haskell
@pytest.mark.parametrize(
    "contents, expected",
    [
        pytest.param(
            HASKELL_COMMENT_BEFORE_PRAGMA, ["correct"], id="comment-before-pragma"
        ),
        pytest.param(HASKELL_MULTILINE_PRAGMA, ["correct"], id="multiline-pragma"),
        pytest.param(HASKELL_OWN_MAIN_HEADER, ["correct"], id="main-header"),
        pytest.param(HASKELL_OWN_SUBMISSION_HEADER, ["correct"], id="own-header"),
        pytest.param(
            HASKELL_ONLY_PRAGMA, ["compilation error", "wrong"], id="only-pragma"
        ),
    ],
)
def test_haskell_submission_header(
    contents: str, expected: list[str], tmp_path: Path, pytestconfig: pytest.Config
):
    resources = tmp_path / "resources"
    resources.mkdir()
    workdir = tmp_path / "workdir"
    workdir.mkdir()
    (resources / "plan.yaml").write_text(
        '- tab: "Tests"\n  testcases:\n    - stdout: "Hello"\n'
    )
    source = tmp_path / "submission.hs"
    source.write_text(contents)
    conf = configuration(
        pytestconfig,
        "echo",
        "haskell",
        workdir,
        "plan.yaml",
        options={"source": source, "resources": resources},
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == expected


@pytest.mark.haskell
def test_haskell_runtime_error_links_call_site(
    tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig, "echo-function", "haskell", tmp_path, "one.tson", "error"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert "runtime error" in updates.find_status_enum()
    call_site = (
        'error, called at <a href="#" class="tab-link" data-tab="code" '
        'data-line="2">&lt;code&gt;:2</a>:10 in main:Submission'
    )
    descriptions = [
        update["message"]["description"]
        for update in updates.find_all("append-message")
    ]
    assert any(call_site in description for description in descriptions)


@pytest.mark.haskell
def test_haskell_multiline_code_keeps_its_layout(
    tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo-function",
        "haskell",
        tmp_path,
        "haskell-multiline.json",
        "correct",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"] * 8


def test_haskell_precompiled_helpers_must_match_templates(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
):
    for module in haskell_config.HELPER_MODULES:
        template = haskell_config.TEMPLATES_DIRECTORY / f"{module}.hs"
        shutil.copy(template, tmp_path)
        for ext in ("hi", "o"):
            (tmp_path / f"{module}.{ext}").write_bytes(b"")

    monkeypatch.setattr(haskell_config, "PRECOMPILED_DIRECTORY", tmp_path)
    haskell_config.precompiled_helpers.cache_clear()
    try:
        assert haskell_config.precompiled_helpers() == tmp_path
        haskell_config.precompiled_helpers.cache_clear()
        with (tmp_path / "Values.hs").open("a") as source:
            source.write("-- outdated\n")
        assert haskell_config.precompiled_helpers() is None
    finally:
        haskell_config.precompiled_helpers.cache_clear()


@pytest.mark.haskell
@pytest.mark.skipif(
    haskell_config.precompiled_helpers() is None,
    reason="The image has no precompiled Haskell helpers",
)
def test_haskell_uses_precompiled_helpers(tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig, "echo-function", "haskell", tmp_path, "one.tson", "correct"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]

    # The copies keep the modification time of the image, unless GHC recompiled the
    # helpers. Their contents don't tell: GHC would write the same bytes again.
    precompiled = haskell_config.precompiled_helpers()
    assert precompiled
    for module in haskell_config.HELPER_MODULES:
        for ext in ("hi", "o"):
            used = conf.tested_directory / "common" / f"{module}.{ext}"
            shipped = precompiled / f"{module}.{ext}"
            assert used.stat().st_mtime_ns == shipped.stat().st_mtime_ns


@pytest.mark.parametrize("lang", ["javascript", "typescript"])
def test_js_ts_exception_correct(
    lang: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "js-ts-exceptions",
        lang,
        tmp_path,
        "plan.yaml",
        "correct",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]
    assert len(updates.find_all("append-message")) == 0


@pytest.mark.parametrize("lang", ["javascript", "typescript"])
def test_js_ts_exception_plain_object(
    lang: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "js-ts-exceptions",
        lang,
        tmp_path,
        "plan.yaml",
        "plain-object",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["wrong"]
    assert "geen instantie van Error" in result


@pytest.mark.parametrize("lang", ["javascript", "typescript"])
def test_js_ts_exception_wrong(lang: str, tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig,
        "js-ts-exceptions",
        lang,
        tmp_path,
        "plan.yaml",
        "wrong",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["wrong"]
    assert len(updates.find_all("append-message")) == 1


@pytest.mark.parametrize("lang", ["javascript", "typescript"])
def test_js_ts_exception_wrong_null(
    lang: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "js-ts-exceptions",
        lang,
        tmp_path,
        "plan.yaml",
        "wrong-null",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["wrong"]
    assert len(updates.find_all("append-message")) == 0


@pytest.mark.parametrize("lang", ["javascript", "typescript"])
def test_js_ts_exception_missing_message(
    lang: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "js-ts-exceptions",
        lang,
        tmp_path,
        "plan.yaml",
        "wrong-message",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["wrong"]


@pytest.mark.parametrize("lang", ["javascript", "typescript"])
def test_js_ts_module_state_is_fresh_per_context(
    lang: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "counter",
        lang,
        tmp_path,
        "module-state.yaml",
        "module-state",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct", "correct"]


@pytest.mark.parametrize("exercise", ["echo-function-file-input", "echo-function"])
def test_javascript_async(exercise: str, tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig, exercise, "javascript", tmp_path, "one.tson", "correct-async"
    )
    workdir = Path(conf.resources).parent / "workdir"
    if workdir.exists():
        shutil.copytree(workdir, tmp_path, dirs_exist_ok=True)
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.parametrize("exercise", ["echo-function-file-input", "echo-function"])
def test_typescript_async(exercise: str, tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig, exercise, "typescript", tmp_path, "one.tson", "correct-async"
    )
    workdir = Path(conf.resources).parent / "workdir"
    if workdir.exists():
        shutil.copytree(workdir, tmp_path, dirs_exist_ok=True)
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.csharp
def test_csharp_exception_survives_later_exit(
    tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "csharp-exit",
        "csharp",
        tmp_path,
        "plan.yaml",
        "exception-then-exit",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["runtime error", "correct", "correct"]
    generated = [t["generated"] for t in updates.find_all("close-test")]
    assert generated[0] == "InvalidOperationException: boom"


def test_python_large_int_wrong_answer(tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig,
        "factorial",
        "python",
        tmp_path,
        "plan.yaml",
        "wrong-large-int",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["wrong"]


def test_python_nested_namespace(tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig,
        "nested-namespace",
        "python",
        tmp_path,
        "plan.yaml",
        "correct",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"] * 7


@pytest.mark.parametrize(
    "expression, expected",
    [
        (
            "[Grocery('Milk', 3, True), MILK]",
            "[submission.Grocery('Milk', 3, True), submission.MILK]",
        ),
        (
            "{Grocery('Milk', 3, True), MILK}",
            "{submission.Grocery('Milk', 3, True), submission.MILK}",
        ),
        (
            "(Grocery('Milk', 3, True), MILK)",
            "(submission.Grocery('Milk', 3, True), submission.MILK)",
        ),
        (
            "{'milk': Grocery('Milk', 3, True), 'global': MILK}",
            "{'milk': submission.Grocery('Milk', 3, True), 'global': submission.MILK}",
        ),
        (
            "[[Grocery('Milk', 3, True)], {'milk': MILK}]",
            "[[submission.Grocery('Milk', 3, True)], {'milk': submission.MILK}]",
        ),
        (
            "groceries = [Grocery('Milk', 3, True), MILK]",
            "groceries = [submission.Grocery('Milk', 3, True), submission.MILK]",
        ),
        (
            "basket_total(Basket([MILK]))",
            "submission.basket_total(submission.Basket([submission.MILK]))",
        ),
    ],
)
def test_python_nested_values_keep_submission_namespace(
    expression: str, expected: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(pytestconfig, "", "python", tmp_path)
    bundle = create_bundle(conf, sys.stdout, Suite())

    statement = parse_string(expression)
    if isinstance(statement, Assignment):
        statement = prepare_assignment(bundle, statement)
    else:
        statement = prepare_expression(bundle, statement)

    assert convert_statement(statement, True) == expected


@pytest.mark.parametrize(
    "language",
    [
        pytest.param("javascript", marks=pytest.mark.javascript),
        pytest.param("typescript", marks=pytest.mark.typescript),
    ],
)
def test_javascript_description_keeps_await_in_strings(
    language: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(pytestconfig, "", language, tmp_path)
    bundle = create_bundle(conf, sys.stdout, Suite())
    statement = 'echo("await you")'
    assert render_one_statement(bundle, statement) == statement


@pytest.mark.parametrize(
    "language, source, name, void_name",
    [
        pytest.param(
            "c",
            "int total(int a, int b) {\n    return a + b;\n}\n\n"
            "void total_all(int* values, int length) {\n}\n",
            "total",
            "total_all",
            marks=pytest.mark.c,
            id="c",
        ),
        pytest.param(
            "cpp",
            "int total(int a, int b) {\n    return a + b;\n}\n\n"
            "void total_all(std::vector<int> values) {\n}\n",
            "total",
            "total_all",
            marks=pytest.mark.cpp,
            id="cpp",
        ),
        pytest.param(
            "csharp",
            "class Submission\n{\n"
            "    public static int Total(int a, int b)\n    {\n"
            "        return a + b;\n    }\n\n"
            "    public static void TotalAll(int[] values)\n    {\n    }\n}\n",
            "Total",
            "TotalAll",
            marks=pytest.mark.csharp,
            id="csharp",
        ),
        pytest.param(
            "java",
            "class Submission {\n"
            "    public static int total(int a, int b) {\n        return a + b;\n    }\n\n"
            "    public static void totalAll(int[] values) {\n    }\n}\n",
            "total",
            "totalAll",
            marks=pytest.mark.java,
            id="java",
        ),
    ],
)
def test_is_void_method_matches_whole_names(
    language: str,
    source: str,
    name: str,
    void_name: str,
    tmp_path: Path,
    pytestconfig: pytest.Config,
):
    submission = tmp_path / "submission.txt"
    submission.write_text(source)
    conf = configuration(
        pytestconfig, "", language, tmp_path, options={"source": submission}
    )
    bundle = create_bundle(conf, sys.stdout, Suite())

    assert not bundle.language.is_void_method(name)
    assert bundle.language.is_void_method(void_name)


@pytest.mark.parametrize(
    "language, source",
    [
        pytest.param(
            "c",
            "void test\u0301(int* values, int length) {\n}\n",
            marks=pytest.mark.c,
            id="c",
        ),
        pytest.param(
            "cpp",
            "void test\u0301(std::vector<int> values) {\n}\n",
            marks=pytest.mark.cpp,
            id="cpp",
        ),
        pytest.param(
            "csharp",
            "class Submission\n{\n"
            "    public static void test\u0301(int[] values)\n    {\n    }\n}\n",
            marks=pytest.mark.csharp,
            id="csharp",
        ),
        pytest.param(
            "java",
            "class Submission {\n"
            "    public static void test\u0301(int[] values) {\n    }\n}\n",
            marks=pytest.mark.java,
            id="java",
        ),
    ],
)
def test_is_void_method_matches_names_ending_in_combining_mark(
    language: str,
    source: str,
    tmp_path: Path,
    pytestconfig: pytest.Config,
):
    submission = tmp_path / "submission.txt"
    submission.write_text(source)
    conf = configuration(
        pytestconfig, "", language, tmp_path, options={"source": submission}
    )
    bundle = create_bundle(conf, sys.stdout, Suite())

    assert bundle.language.is_void_method("test\u0301")


@pytest.mark.parametrize(
    "convert",
    [
        pytest.param(c_convert_value, marks=pytest.mark.c, id="c"),
        pytest.param(CPPGenerator().convert_value, marks=pytest.mark.cpp, id="cpp"),
        pytest.param(java_convert_value, marks=pytest.mark.java, id="java"),
    ],
)
@pytest.mark.parametrize(
    "data,expected",
    [
        (5.0, "5.0"),
        (Decimal(5), "5"),
        (Decimal(2**31), "2147483648L"),
    ],
)
def test_c_cpp_java_integer_accepts_float_and_decimal_data(convert, data, expected):
    value = NumberType(type=BasicNumericTypes.INTEGER, data=data)
    assert convert(value) == expected


@pytest.mark.parametrize(
    "language,literal,expected",
    [
        pytest.param(
            SupportedLanguage.HASKELL,
            "Submission.search 5 (Submission.insert 5 empty)",
            "search 5 (insert 5 empty)",
            marks=pytest.mark.haskell,
            id="haskell",
        ),
        pytest.param(
            SupportedLanguage.HASKELL,
            'Submission.echo "Submission.x \\" Submission.y"',
            'echo "Submission.x \\" Submission.y"',
            marks=pytest.mark.haskell,
            id="haskell-string-literal",
        ),
        pytest.param(
            SupportedLanguage.JAVASCRIPT,
            "submission.search(5, submission.insert(5, empty))",
            "submission.search(5, submission.insert(5, empty))",
            marks=pytest.mark.javascript,
            id="javascript",
        ),
    ],
)
def test_description_of_language_literal(
    language: SupportedLanguage,
    literal: str,
    expected: str,
    tmp_path: Path,
    pytestconfig: pytest.Config,
):
    conf = configuration(pytestconfig, "", language, tmp_path)
    bundle = create_bundle(conf, sys.stdout, Suite())
    testcase = Testcase(input=LanguageLiterals(literals={language: literal}))
    readable, _ = get_readable_input(bundle, testcase)
    assert readable.description == expected


@pytest.mark.haskell
@pytest.mark.parametrize(
    "statement,expected",
    [
        ("search(5, insert(5, empty))", "search 5 (insert 5 (empty))"),
        ('echo("Submission.x")', 'echo "Submission.x"'),
    ],
)
def test_haskell_description_without_submission_prefix(
    statement: str, expected: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(pytestconfig, "", "haskell", tmp_path)
    bundle = create_bundle(conf, sys.stdout, Suite())
    testcase = Testcase(input=parse_string(statement))
    readable, _ = get_readable_input(bundle, testcase)
    assert readable.description == expected
    assert render_one_statement(bundle, statement) == expected


def _sequence(kind: BasicSequenceTypes | AdvancedSequenceTypes, *numbers: int):
    data: list[Expression] = [
        NumberType(type=BasicNumericTypes.INTEGER, data=n) for n in numbers
    ]
    return SequenceType(type=kind, data=data)


@pytest.mark.parametrize(
    "value, rendered, expected",
    [
        (
            SequenceType(
                type=BasicSequenceTypes.SET,
                data=[
                    _sequence(BasicSequenceTypes.SEQUENCE, 1, 2),
                    _sequence(BasicSequenceTypes.SEQUENCE, 3, 4),
                ],
            ),
            "{(1, 2), (3, 4)}",
            {(1, 2), (3, 4)},
        ),
        (
            SequenceType(
                type=BasicSequenceTypes.SET,
                data=[_sequence(BasicSequenceTypes.SEQUENCE, 1)],
            ),
            "{(1,)}",
            {(1,)},
        ),
        (
            SequenceType(
                type=BasicSequenceTypes.SET,
                data=[
                    _sequence(BasicSequenceTypes.SET, 1, 2),
                    _sequence(BasicSequenceTypes.SET),
                    _sequence(AdvancedSequenceTypes.TUPLE, 5),
                ],
            ),
            "{frozenset({1, 2}), frozenset(), (5,)}",
            {frozenset({1, 2}), frozenset(), (5,)},
        ),
        (
            ObjectType(
                type=BasicObjectTypes.MAP,
                data=[
                    ObjectKeyValuePair(
                        key=_sequence(BasicSequenceTypes.SEQUENCE, 1, 2),
                        value=NumberType(type=BasicNumericTypes.INTEGER, data=3),
                    )
                ],
            ),
            "{(1, 2): 3}",
            {(1, 2): 3},
        ),
    ],
)
def test_python_set_elements_and_map_keys_are_hashable(value, rendered, expected):
    result = convert_statement(value)
    assert result == rendered
    assert eval(result) == expected


@pytest.mark.kotlin
@pytest.mark.parametrize(
    ("source", "expected"),
    [
        (
            "fun main(vararg args: String) {\n}",
            "fun solutionMain(args: Array<String>) {\n}",
        ),
        (
            "// The entry point is fun main() {\nfun main() {\n}",
            (
                "// The entry point is fun main() {\n"
                "fun solutionMain(args: Array<String> = emptyArray()) {\n}"
            ),
        ),
        (
            "fun main() {\n}",
            "fun solutionMain(args: Array<String> = emptyArray()) {\n}",
        ),
        (
            "fun main(args: Array<String>) {\n}",
            "fun solutionMain(args: Array<String>) {\n}",
        ),
        (
            "suspend fun main() {\n}",
            "suspend fun solutionMain(args: Array<String> = emptyArray()) {\n}",
        ),
        ("fun main(x: String) {\n}", "fun main(x: String) {\n}"),
        (
            "/* Entry point */ fun main() {\n}",
            "/* Entry point */ fun solutionMain(args: Array<String> = emptyArray()) {\n}",
        ),
        (
            "fun main(vararg args: StringBuilder) {\n}",
            "fun main(vararg args: StringBuilder) {\n}",
        ),
        (
            '/*\nfun main() {\n    println("old")\n}\n*/\nfun main() {\n    println("Hello")\n}',
            (
                '/*\nfun main() {\n    println("old")\n}\n*/\n'
                "fun solutionMain(args: Array<String> = emptyArray()) {\n"
                '    println("Hello")\n}'
            ),
        ),
        (
            "val x = 1 // fun main() {\nfun main() {\n}",
            (
                "val x = 1 // fun main() {\n"
                "fun solutionMain(args: Array<String> = emptyArray()) {\n}"
            ),
        ),
    ],
    ids=[
        "vararg",
        "main-in-comment",
        "no-args",
        "array-args",
        "suspend",
        "string",
        "closed-block-comment",
        "vararg-string-prefix",
        "commented-out-block",
        "trailing-line-comment",
    ],
)
def test_kotlin_main_is_renamed(source: str, expected: str, tmp_path: Path):
    solution = tmp_path / "submission.kt"
    solution.write_text(source)
    language_class("kotlin")().modify_solution(solution)
    assert solution.read_text() == expected


@pytest.mark.kotlin
@pytest.mark.parametrize(
    "source",
    [
        'fun main(vararg args: String) {\n    println("Hello")\n}\n',
        '// The entry point is fun main() {\nfun main() {\n    println("Hello")\n}\n',
    ],
    ids=["vararg", "main-in-comment"],
)
def test_kotlin_main_forms(source: str, tmp_path: Path, pytestconfig: pytest.Config):
    resources = tmp_path / "resources"
    resources.mkdir()
    (resources / "plan.yaml").write_text(
        '- tab: "Tests"\n  testcases:\n    - stdout: "Hello"\n'
    )
    submission = tmp_path / "submission.kt"
    submission.write_text(source)
    workdir = tmp_path / "workdir"
    workdir.mkdir()
    conf = configuration(
        pytestconfig,
        "echo",
        "kotlin",
        workdir,
        "plan.yaml",
        options={"source": submission, "resources": resources},
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.python
@pytest.mark.parametrize(
    ("solution", "crash_line"),
    [
        ("crash-first-import", "line 1, in <module>"),
        ("crash-second-import", "line 4, in <module>"),
    ],
)
def test_python_import_traceback_hides_harness_frames(
    solution: str,
    crash_line: str,
    tmp_path: Path,
    pytestconfig: pytest.Config,
):
    conf = configuration(
        pytestconfig, "python-import-crash", "python", tmp_path, "suite.yaml", solution
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    texts = [t["generated"] for t in updates.find_all("close-test")]
    stderr = next(t for t in texts if "ZeroDivisionError" in t)
    assert "execution_" not in stderr
    assert "importlib" not in stderr
    assert crash_line in stderr
    assert "ZeroDivisionError: division by zero" in stderr


@pytest.mark.python
@pytest.mark.parametrize("literal", ["()", "(1,)", "(1, 2)"])
def test_python_tuple_literal(literal: str):
    assert convert_statement(parse_string(literal)) == literal


@pytest.mark.python
def test_python_one_element_tuple_argument(tmp_path: Path, pytestconfig: pytest.Config):
    (tmp_path / "plan.yaml").write_text(
        """
- tab: "kinds"
  testcases:
    - expression: "kind((1,))"
      return: "tuple"
"""
    )
    source = tmp_path / "submission.py"
    source.write_text("def kind(x):\n    return type(x).__name__\n")
    conf = configuration(
        pytestconfig,
        "echo-function",
        "python",
        tmp_path,
        "plan.yaml",
        options={"source": source, "resources": tmp_path},
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]
    description = updates.find_next("start-testcase")["description"]["description"]
    assert description == "kind((1,))"


@pytest.mark.python
@pytest.mark.parametrize("literal", ["set()", "{1}"])
def test_python_set_literal(literal: str):
    assert convert_statement(parse_string(literal)) == literal


@pytest.mark.python
def test_python_empty_set_argument(tmp_path: Path, pytestconfig: pytest.Config):
    (tmp_path / "plan.yaml").write_text(
        """- tab: "kinds"
  testcases:
    - expression: "kind(set())"
      return: "set"
"""
    )
    source = tmp_path / "submission.py"
    source.write_text("def kind(x):\n    return type(x).__name__\n")
    conf = configuration(
        pytestconfig,
        "echo-function",
        "python",
        tmp_path,
        "plan.yaml",
        options={"source": source, "resources": tmp_path},
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]
    description = updates.find_next("start-testcase")["description"]["description"]
    assert description == "kind(set())"


def test_python_execution_loads_slow_modules_on_first_use(
    tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig, "echo", "python", tmp_path, "one.tson", "correct"
    )
    execute_config(conf)
    [execution] = tmp_path.rglob("common/execution_0.py")
    slow = {"dataclasses", "decimal", "json", "traceback"}
    code = (
        "import runpy, sys\n"
        f"runpy.run_path({execution.name!r})\n"
        f"print('\\nloaded:', *sorted({slow!r} & set(sys.modules)))\n"
    )
    process = subprocess.run(
        [sys.executable, "-W", "ignore", "-c", code],
        cwd=execution.parent,
        input="input-1\n",
        capture_output=True,
        text=True,
        check=True,
    )
    assert process.stdout.splitlines()[-1] == "loaded:"
