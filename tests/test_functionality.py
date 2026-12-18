"""
Testcases for specific functionality. These tests ensure the judge works.
These tests are a compromise: they don't test the complete output, but this does
make them usable for multiple languages.

Running the tests should happen in with the root directory (the one with src/ and
tests/) as the working directory.
"""

import sys
from pathlib import Path

import pytest
from pytest_mock import MockerFixture

from tested.cli import CommandDict
from tested.configs import create_bundle
from tested.dodona import Status
from tested.features import Construct
from tested.internationalization import get_i18n_string
from tested.judge.execution import ExecutionResult
from tested.languages import get_language, language_class
from tested.languages.generation import get_readable_input
from tested.oracles import text
from tested.testsuite import (
    ContentPath,
    Context,
    MainInput,
    Suite,
    Tab,
    Testcase,
    TextData,
)
from tests.language_markers import (
    ALL_LANGUAGES,
    ALL_SPECIFIC_LANGUAGES,
    EXCEPTION_LANGUAGES,
    OBJECT_LANGUAGES,
    all_languages_except,
)
from tests.manual_utils import assert_valid_output, configuration, execute_config


@pytest.mark.parametrize("language", ALL_LANGUAGES)
def test_global_variable(language: str, tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig, "global", language, tmp_path, "one.tson", "correct"
    )
    if (
        Construct.GLOBAL_VARIABLES
        not in get_language(None, conf.programming_language).supported_constructs()
    ):
        pytest.skip("Language doesn't support global variables")
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.parametrize("language", ALL_LANGUAGES)
def test_global_variable_yaml(
    language: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig, "global", language, tmp_path, "plan.yaml", "correct"
    )
    if (
        Construct.GLOBAL_VARIABLES
        not in get_language(None, conf.programming_language).supported_constructs()
    ):
        pytest.skip("Language doesn't support global variables")
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.parametrize(
    "language, comment_start",
    [
        ("bash", "#"),
        ("python", "#"),
        ("kotlin", "//"),
        ("csharp", "//"),
        ("java", "//"),
        ("c", "//"),
        ("javascript", "//"),
        ("haskell", "--"),
    ],
)
def test_global_comment(
    language: str, comment_start: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "global",
        language,
        tmp_path,
        "plan_no_description.yaml",
        "correct",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    description = updates.find_next("start-testcase")

    assert "description" in description and "description" in description["description"]
    assert description["description"]["description"].endswith(
        f"{comment_start} The name of the global variable"
    )


@pytest.mark.parametrize("language", ALL_LANGUAGES)
def test_global_no_comment(language: str, tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig, "global", language, tmp_path, "plan.yaml", "correct"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    description = updates.find_next("start-testcase")

    assert "description" in description and "description" in description["description"]
    assert description["description"]["description"] == "Hallo"


@pytest.mark.parametrize("language", ALL_LANGUAGES)
def test_global_comment_description(
    language: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "global",
        language,
        tmp_path,
        "comment_description_plan.yaml",
        "correct",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    description = updates.find_next("start-testcase")

    assert "description" in description and "description" in description["description"]
    assert description["description"]["description"] == "Hallo # This is a greeting"


@pytest.mark.parametrize("lang", EXCEPTION_LANGUAGES)
def test_generic_exception_wrong(
    lang: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig, "division", lang, tmp_path, "plan-generic-exception.json", "wrong"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["wrong"]


@pytest.mark.parametrize("lang", EXCEPTION_LANGUAGES)
def test_generic_exception_correct(
    lang: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "division",
        lang,
        tmp_path,
        "plan-generic-exception.json",
        "correct",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.parametrize("lang", EXCEPTION_LANGUAGES)
def test_generic_exception_wrong_error(
    lang: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "division",
        lang,
        tmp_path,
        "plan-generic-exception.json",
        "wrong-error",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["wrong"]


@pytest.mark.parametrize("lang", OBJECT_LANGUAGES)
def test_assignment_and_use_in_expression(
    lang: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig, "isbn", lang, tmp_path, "one-with-assignment.tson", "solution"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    # Assert that the empty context testcase is not shown, while the assignment
    # and expression testcase are shown.
    assert len(updates.find_all("start-testcase")) == 2
    # Assert the only one test was executed.
    assert updates.find_status_enum() == ["correct"]
    assert len(updates.find_all("start-test")) == 1


@pytest.mark.parametrize(
    "lang",
    [
        "python",
        "java",
        "kotlin",
        "csharp",
        "typescript",
        "javascript",
        pytest.param("haskell", marks=pytest.mark.haskell),
    ],
)
def test_assignment_and_use_in_expression_list(
    lang: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "isbn-list",
        lang,
        tmp_path,
        "one-with-assignment.tson",
        "solution",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    # Assert that the empty context testcase is not shown, while the assignment
    # and expression testcase are shown.
    assert len(updates.find_all("start-testcase")) == 2
    # Assert the only one test was executed.
    assert updates.find_status_enum() == ["correct"]
    assert len(updates.find_all("start-test")) == 1


@pytest.mark.parametrize("lang", OBJECT_LANGUAGES)
def test_crashing_assignment_with_before(
    lang: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "isbn",
        lang,
        tmp_path,
        f"one-with-crashing-assignment-{lang}.tson",
        "solution",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    # Only the assignment was started.
    assert len(updates.find_all("start-testcase")) == 2
    print(updates.find_status_enum())
    if lang == "cpp":
        # cpp doesn't crash on an uninitialised vector (as they are always validly initialised upon definition)
        assert updates.find_status_enum() == ["runtime error", "wrong"]
    else:
        assert updates.find_status_enum() == ["runtime error", "runtime error", "wrong"]
    # Assert the exception is included.
    assert updates.find_next("start-test")["channel"] == "exception"


@pytest.mark.parametrize(
    "lang",
    [
        "c",
        pytest.param("haskell", marks=pytest.mark.haskell),
    ],
)
def test_heterogeneous_arguments_are_detected(
    lang: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(pytestconfig, "isbn", lang, tmp_path, "full.tson", "solution")
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert len(updates.find_all("start-testcase")) == 0
    assert updates.find_status_enum() == ["internal error"]


def test_missing_key_types_detected(tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig, "objects", "python", tmp_path, "missing_key_types.yaml", "correct"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert len(updates.find_all("start-testcase")) == 0
    assert updates.find_status_enum() == ["internal error"]


def test_missing_key_types_detected_js_object(
    tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "objects",
        "javascript",
        tmp_path,
        "missing_key_types_js_object.yaml",
        "correct",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert len(updates.find_all("start-testcase")) == 0
    assert updates.find_status_enum() == ["internal error"]


@pytest.mark.parametrize(
    "suite", ["missing_key_types_js_dictionary", "missing_key_types"]
)
def test_missing_key_types_detected_js_dictionary(
    suite: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig, "objects", "javascript", tmp_path, f"{suite}.yaml", "correct"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert len(updates.find_all("start-testcase")) == 1
    assert updates.find_status_enum() == ["correct"]


def test_missing_key_types_detected_ts_object(
    tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "objects",
        "typescript",
        tmp_path,
        "missing_key_types_js_object.yaml",
        "correct",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert len(updates.find_all("start-testcase")) == 0
    assert updates.find_status_enum() == ["internal error"]


@pytest.mark.parametrize(
    "suite", ["missing_key_types_js_dictionary", "missing_key_types"]
)
def test_missing_key_types_detected_ts_dictionary(
    suite: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig, "objects", "typescript", tmp_path, f"{suite}.yaml", "correct"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert len(updates.find_all("start-testcase")) == 1
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.parametrize("lang", ["java"])
def test_advanced_types_are_allowed(
    lang: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "objects",
        lang,
        tmp_path,
        "advanced_values_in_set.yaml",
        "correct",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert len(updates.find_all("start-testcase")) == 1
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.parametrize("language", ALL_LANGUAGES)
def test_batch_compilation(
    language: str, tmp_path: Path, pytestconfig: pytest.Config, mocker: MockerFixture
):
    config_ = {"options": {"mode": "batch"}}
    lang_class = language_class(language)
    spy = mocker.spy(lang_class, "compilation")
    conf = configuration(
        pytestconfig, "echo", language, tmp_path, "two.tson", "correct", config_
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert len(updates.find_all("start-testcase")) == 2
    assert updates.find_status_enum() == ["correct"] * 2
    assert spy.call_count == 1


def assert_precompilation_error_reported_once(updates: CommandDict, contexts: int):
    first_tab = updates.index(updates.find_next("start-tab"))
    before_tabs = CommandDict(updates[:first_tab])
    in_tabs = CommandDict(updates[first_tab:])
    assert before_tabs.find_all("append-message")
    assert before_tabs.find_status_enum() == ["compilation error"]
    assert "compilation error" not in in_tabs.find_status_enum()
    not_executed = get_i18n_string("judge.evaluation.not-executed")
    assert [m["message"] for m in in_tabs.find_all("append-message")] == [
        not_executed
    ] * contexts
    assert len(in_tabs.find_all("start-context")) == contexts


@pytest.mark.parametrize("language", ALL_LANGUAGES)
def test_batch_compilation_fallback_skipped_for_main_only_suite(
    language: str, tmp_path: Path, pytestconfig: pytest.Config, mocker: MockerFixture
):
    config_ = {"options": {"allow_fallback": True}}
    lang_class = language_class(language)
    spy = mocker.spy(lang_class, "compilation")
    conf = configuration(
        pytestconfig, "echo", language, tmp_path, "two.tson", "comp-error", config_
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert len(updates.find_all("start-testcase")) == 2
    assert updates.find_status_enum() == ["compilation error", "wrong", "wrong"]
    assert_precompilation_error_reported_once(updates, contexts=2)
    assert spy.call_count == 1


def test_context_after_code_suite_passes_with_correct_solution(
    tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo",
        "c",
        tmp_path,
        "three-contexts-after.yaml",
        "global-total",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"] * 3


def test_batch_compilation_fallback_taken_for_main_only_suite_with_after_code(
    tmp_path: Path, pytestconfig: pytest.Config, mocker: MockerFixture
):
    config_ = {"options": {"allow_fallback": True}}
    spy = mocker.spy(language_class("c"), "compilation")
    conf = configuration(
        pytestconfig,
        "echo",
        "c",
        tmp_path,
        "three-contexts-after.yaml",
        "global-misnamed",
        config_,
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == [
        "correct",
        "compilation error",
        "correct",
    ]
    assert spy.call_count == 4


@pytest.mark.parametrize("language", ALL_LANGUAGES)
def test_batch_compilation_fallback(
    language: str, tmp_path: Path, pytestconfig: pytest.Config, mocker: MockerFixture
):
    config_ = {"options": {"allow_fallback": True}}
    lang_class = language_class(language)
    spy = mocker.spy(lang_class, "compilation")
    conf = configuration(
        pytestconfig,
        "echo-function",
        language,
        tmp_path,
        "two-tabs.yaml",
        "comp-error",
        config_,
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert len(updates.find_all("start-testcase")) == 2
    assert updates.find_status_enum() == ["compilation error"] * 2
    # The precompilation plus one compilation per tab.
    assert spy.call_count == 3


@pytest.mark.parametrize("language", ALL_LANGUAGES)
def test_batch_compilation_no_fallback(
    language: str, tmp_path: Path, pytestconfig: pytest.Config, mocker: MockerFixture
):
    config_ = {"options": {"allow_fallback": False}}
    lang_class = language_class(language)
    spy = mocker.spy(lang_class, "compilation")
    conf = configuration(
        pytestconfig, "echo", language, tmp_path, "two.tson", "comp-error", config_
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert len(updates.find_all("start-tab")) == 1
    assert updates.find_status_enum() == ["compilation error", "wrong", "wrong"]
    assert_precompilation_error_reported_once(updates, contexts=2)
    assert spy.call_count == 1


def test_csharp_compilation_error_in_generated_code_is_shown(
    tmp_path: Path, pytestconfig: pytest.Config
):
    config_ = {"options": {"allow_fallback": False}}
    conf = configuration(
        pytestconfig, "echo", "csharp", tmp_path, "two.tson", "private-main", config_
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["compilation error", "wrong", "wrong"]
    assert_precompilation_error_reported_once(updates, contexts=2)
    assert "CS0122" in result


@pytest.mark.parametrize("language", ALL_LANGUAGES)
def test_batch_compilation_no_fallback_runtime(
    language: str, tmp_path: Path, pytestconfig: pytest.Config
):
    config_ = {"options": {"allow_fallback": False}}
    conf = configuration(
        pytestconfig, "echo", language, tmp_path, "two.tson", "run-error", config_
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert len(updates.find_all("start-testcase")) == 2
    # One wrong status for every stderr + stdout
    assert len(updates.find_status_enum()) >= 4
    # There could be more wrongs: some languages might modify the exit code
    assert all(s in ("runtime error", "wrong") for s in updates.find_status_enum())


@pytest.mark.python
def test_unit_without_main_file_does_not_fail_later_units(
    tmp_path: Path, pytestconfig: pytest.Config, monkeypatch: pytest.MonkeyPatch
):
    python = language_class("python")
    original = python.find_main_file

    def find_main_file(self, files, name):
        if name.endswith("_0"):
            return Status.COMPILATION_ERROR
        return original(self, files, name)

    monkeypatch.setattr(python, "find_main_file", find_main_file)
    conf = configuration(
        pytestconfig,
        "echo",
        "python",
        tmp_path,
        "two-contexts-stdin.yaml",
        "correct",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["compilation error", "correct"]


@pytest.mark.parametrize("language", ["python"])
@pytest.mark.parametrize(
    "suite, tabs, contexts, not_executed",
    [
        # Contexts 1 and 2 share an execution, context 3 has stdin and starts a new one.
        ("plan-crash.yaml", 1, 3, [1]),
        # Each execution crashes after its first context, across tabs.
        ("plan-crash-tabs.yaml", 3, 4, [1, 3]),
    ],
)
def test_crash_keeps_remaining_contexts_of_execution(
    language: str,
    suite: str,
    tabs: int,
    contexts: int,
    not_executed: list[int],
    tmp_path: Path,
    pytestconfig: pytest.Config,
):
    conf = configuration(pytestconfig, "echo", language, tmp_path, suite, "crash")
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert len(updates.find_all("start-tab")) == tabs
    assert len(updates.find_all("close-tab")) == tabs
    assert len(updates.find_all("start-context")) == contexts
    close_contexts = updates.find_all("close-context")
    assert len(close_contexts) == contexts
    # Only the skipped contexts are reported as not executed.
    assert [i for i, c in enumerate(close_contexts) if c.get("accepted") is False] == (
        not_executed
    )
    assert [u["message"] for u in updates.find_all("append-message")] == [
        get_i18n_string("judge.evaluation.not-executed")
    ] * len(not_executed)


@pytest.mark.parametrize("language", ["python"])
def test_not_executed_context_keeps_its_exit_code(
    language: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo",
        language,
        tmp_path,
        "plan-timeout-exit-codes.yaml",
        "slow-exit",
        {"time_limit": 3},
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    # The first context times out, whether during startup or during the sleep.
    start_contexts = [
        i for i, u in enumerate(updates) if u["command"] == "start-context"
    ]
    assert len(start_contexts) == 2
    second = updates[start_contexts[1] :]
    close = next(i for i, u in enumerate(second) if u["command"] == "close-context")
    second = second[: close + 1]
    assert second[-1]["accepted"] is False
    tests = [u for u in second if u["command"] == "start-test"]
    assert [(t["channel"], t["expected"]) for t in tests] == [("exit code", "1")]


@pytest.mark.parametrize("lang", all_languages_except("haskell"))
def test_program_params(lang: str, tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(pytestconfig, "sum", lang, tmp_path, "short.tson", "correct")
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct", "correct", "correct", "correct"]
    assert len(updates.find_all("start-testcase")) == 3
    assert len(updates.find_all("start-test")) == 4


@pytest.mark.parametrize(
    "lang",
    [
        *all_languages_except("haskell", "c"),
        pytest.param(
            "c",
            marks=pytest.mark.xfail(
                strict=True,
                reason="exit(0) ends the execution: https://github.com/dodona-edu/universal-judge/issues/431",
            ),
        ),
    ],
)
def test_program_params_in_one_execution(
    lang: str, tmp_path: Path, pytestconfig: pytest.Config
):
    # Without exit code checks, the planner puts all main calls in one execution.
    conf = configuration(
        pytestconfig, "sum", lang, tmp_path, "same-unit.tson", "correct"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct", "correct", "correct"]


@pytest.mark.parametrize("language", OBJECT_LANGUAGES)
def test_objects(language: str, tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig, "objects", language, tmp_path, "plan.tson", "correct"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"] * 2
    assert len(updates.find_all("start-testcase")) == 3


@pytest.mark.parametrize("language", OBJECT_LANGUAGES)
def test_objects_chained(language: str, tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig, "objects", language, tmp_path, "chained.tson", "correct"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"] * 3
    assert len(updates.find_all("start-testcase")) == 3


@pytest.mark.parametrize("language", OBJECT_LANGUAGES)
def test_property_assignment(
    language: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "objects",
        language,
        tmp_path,
        "property_assignment.yaml",
        "correct",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"] * 1
    assert len(updates.find_all("start-testcase")) == 3


@pytest.mark.parametrize("language", OBJECT_LANGUAGES)
def test_counter(language: str, tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig, "counter", language, tmp_path, "plan.yaml", "solution"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"] * 3
    assert len(updates.find_all("start-testcase")) == 7


@pytest.mark.parametrize("language", OBJECT_LANGUAGES)
def test_counter_chained(language: str, tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig, "counter", language, tmp_path, "chained.yaml", "solution"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"] * 3
    assert len(updates.find_all("start-testcase")) == 4


@pytest.mark.parametrize("language", OBJECT_LANGUAGES)
def test_objects_yaml(language: str, tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig, "objects", language, tmp_path, "plan.yaml", "correct"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"] * 2
    assert len(updates.find_all("start-testcase")) == 3


@pytest.mark.parametrize(
    "language",
    [
        "c",
        pytest.param("haskell", marks=pytest.mark.haskell),
    ],
)
def test_objects_error(language: str, tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig, "objects", language, tmp_path, "plan.tson", "correct"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["internal error"]


@pytest.mark.parametrize(
    "language,result",
    [
        ("python", ["correct"]),
        ("csharp", ["correct"]),
        ("java", ["internal error"]),
        ("c", ["internal error"]),
        ("cpp", ["internal error"]),
        ("javascript", ["correct"]),
        ("typescript", ["correct"]),
        ("haskell", ["internal error"]),
    ],
)
def test_named_parameters(
    language: str, result: list, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig, "echo-function", language, tmp_path, "one-named.tson", "correct"
    )
    all_results = execute_config(conf)
    updates = assert_valid_output(all_results, pytestconfig)
    assert updates.find_status_enum() == result


@pytest.mark.parametrize("language", ["javascript", "typescript"])
def test_function_call_after_main_call(
    language: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo-function",
        language,
        tmp_path,
        "main-then-function.yaml",
        "top-level-output",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct", "correct"]


def test_timeouts_propagate_to_contexts():
    execution_result = ExecutionResult(
        stdout="--PaqJwrEn0-- SEP--pBoq4YdEP-- SEP",
        stderr="--PaqJwrEn0-- SEP--pBoq4YdEP-- SEP",
        exit=0,
        timeout=True,
        memory=False,
        context_separator="--PaqJwrEn0-- SEP",
        testcase_separator="--pBoq4YdEP-- SEP",
        results="--PaqJwrEn0-- SEP--pBoq4YdEP-- SEP",
        exceptions="--PaqJwrEn0-- SEP--pBoq4YdEP-- SEP",
    )
    context_results = execution_result.to_context_results()
    assert len(context_results) == 1
    context_result = context_results[0]
    assert context_result.timeout
    assert not context_result.memory
    assert context_result.exit == 0
    assert context_result.stdout == execution_result.testcase_separator
    assert context_result.stderr == execution_result.testcase_separator
    assert context_result.results == execution_result.testcase_separator
    assert context_result.exceptions == execution_result.testcase_separator


@pytest.mark.parametrize(
    "language_and_expected",
    [
        ("csharp", '(Coords) {"X":5.5,"Y":7.5}'),
        ("java", "Coord[x=5, y=7]"),
        ("cpp", "Coord[x=5, y=7]"),
        ("javascript", '(Coord) {"x":5,"y":7}'),
        ("typescript", '(Coord) {"x":5,"y":7}'),
        ("kotlin", "Coord(x=5, y=6)"),
        ("python", "(<class 'submission.Coord'>) Coord(x=5, y=6)"),
    ],
)
def test_unknown_return_type(
    tmp_path: Path, pytestconfig: pytest.Config, language_and_expected: tuple[str, str]
):
    language, expected = language_and_expected
    conf = configuration(
        pytestconfig,
        "echo-function",
        language,
        tmp_path,
        "one.tson",
        "unknown-return-type",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["wrong"]
    received_data = updates.find_next("close-test")["generated"]
    assert received_data == expected


@pytest.mark.parametrize("language", ALL_SPECIFIC_LANGUAGES)
def test_expected_no_return_but_got_some(
    language: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo-function",
        language,
        tmp_path,
        "expected_no_return_but_got_some.yaml",
        "correct",
    )

    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["wrong"]


@pytest.mark.parametrize("language", ALL_SPECIFIC_LANGUAGES)
def test_expected_no_return_and_got_none(
    language: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo-function",
        language,
        tmp_path,
        "expected_no_return_and_got_none.yaml",
        "correct",
    )

    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == []


@pytest.mark.parametrize("language", ALL_SPECIFIC_LANGUAGES)
def test_expected_return_but_got_none(
    language: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo-function",
        language,
        tmp_path,
        "expected_return_but_got_none.yaml",
        "correct",
    )

    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["wrong"]


@pytest.mark.parametrize("language", ALL_SPECIFIC_LANGUAGES)
def test_expected_return_and_got_some(
    language: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo-function",
        language,
        tmp_path,
        "expected_return_and_got_some.yaml",
        "correct",
    )

    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]


@pytest.mark.parametrize("language", ALL_SPECIFIC_LANGUAGES)
def test_ignored_return_and_got_some(
    language: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo-function",
        language,
        tmp_path,
        "ignored_return_but_got_some.json",
        "correct",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == []  # Empty means correct


def test_ignored_channels_are_correct_and_hidden(
    tmp_path: Path, pytestconfig: pytest.Config
):
    # The solution prints on stdout at top level, which would be wrong without !ignored.
    conf = configuration(
        pytestconfig,
        "echo-function",
        "python",
        tmp_path,
        "ignored_channels.yaml",
        "top-level-output",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == []  # Empty means correct
    assert not [x for x in updates if x["command"] == "start-test"]


@pytest.mark.parametrize("language", ALL_SPECIFIC_LANGUAGES)
def test_language_literals_work(
    language: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo-function",
        language,
        tmp_path,
        "one-language-literals.yaml",
        "correct",
    )

    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]


# Check that the test suite is valid with a correct submission.
# This test suite is used for the test below "test_output_in_script_is_caught".
@pytest.mark.parametrize("language", ["python", "javascript", "typescript", "bash"])
def test_two_suite_is_valid(language: str, tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig,
        "echo-function",
        "python",
        tmp_path,
        "two.yaml",
        "correct",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"] * 2


@pytest.mark.parametrize("language", ["python", "javascript", "typescript", "bash"])
def test_output_in_script_is_caught(
    language: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo-function",
        language,
        tmp_path,
        "two.yaml",
        "top-level-output",
    )
    result = execute_config(conf)
    print(result)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["wrong", "correct", "correct"]


def test_main_call_quotes(tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig,
        "echo-function",
        "bash",
        tmp_path,
        "two.yaml",
        "top-level-output",
    )
    the_input = Testcase(
        input=MainInput(arguments=["hello", "it's", "$yes", "--hello=no", "-hello"])
    )
    suite = Suite(tabs=[Tab(contexts=[Context(testcases=[the_input])], name="hallo")])
    bundle = create_bundle(conf, sys.stdout, suite)
    actual, _ = get_readable_input(bundle, the_input)

    assert (
        actual.description == "$ submission hello 'it'\"'\"'s' '$yes' --hello=no -hello"
    )


def test_stdin_and_arguments_single_line_use_herestring(
    tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo-function",
        "bash",
        tmp_path,
        "two.yaml",
        "top-level-output",
    )
    the_input = Testcase(
        input=MainInput(arguments=["hello"], stdin=TextData(content="One line\n"))
    )
    suite = Suite(tabs=[Tab(contexts=[Context(testcases=[the_input])], name="hallo")])
    bundle = create_bundle(conf, sys.stdout, suite)
    actual, _ = get_readable_input(bundle, the_input)

    assert actual.description == "$ submission hello <<< One line\n"


def test_stdin_and_arguments_use_heredoc(tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig,
        "echo-function",
        "bash",
        tmp_path,
        "two.yaml",
        "top-level-output",
    )
    the_input = Testcase(
        input=MainInput(
            arguments=["hello"], stdin=TextData(content="One line\nSecond line\n")
        )
    )
    suite = Suite(tabs=[Tab(contexts=[Context(testcases=[the_input])], name="hallo")])
    bundle = create_bundle(conf, sys.stdout, suite)
    actual, _ = get_readable_input(bundle, the_input)

    assert (
        actual.description
        == "$ submission hello << 'STDIN'\nOne line\nSecond line\nSTDIN"
    )


def test_stdin_as_file_path(tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig,
        "echo-function",
        "bash",
        tmp_path,
        "two.yaml",
        "top-level-output",
    )
    the_input = Testcase(
        input=MainInput(
            arguments=[],
            stdin=TextData(path="input.txt", content=ContentPath(path="input-url")),
        )
    )
    suite = Suite(tabs=[Tab(contexts=[Context(testcases=[the_input])], name="hallo")])
    bundle = create_bundle(conf, sys.stdout, suite)
    actual, _ = get_readable_input(bundle, the_input)

    assert actual.description == "$ submission < input.txt"


def test_stdin_token_is_unique(tmp_path: Path, pytestconfig: pytest.Config):
    conf = configuration(
        pytestconfig,
        "echo-function",
        "bash",
        tmp_path,
        "two.yaml",
        "top-level-output",
    )
    the_input = Testcase(
        input=MainInput(
            arguments=["hello"], stdin=TextData(content="One line\nSTDIN\n")
        )
    )
    suite = Suite(tabs=[Tab(contexts=[Context(testcases=[the_input])], name="hallo")])
    bundle = create_bundle(conf, sys.stdout, suite)
    actual, _ = get_readable_input(bundle, the_input)

    assert (
        actual.description == "$ submission hello << 'STDINN'\nOne line\nSTDIN\nSTDINN"
    )


@pytest.mark.parametrize("language", ["python"])
def test_exit_in_function_testcase_is_runtime_error(
    language: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo-function",
        language,
        tmp_path,
        "exit-in-function.yaml",
        "exit-in-function",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == [
        "correct",
        "runtime error",
        "wrong",
        "wrong",
    ]
    exit_tests = [
        x for x in updates.find_all("start-test") if x["channel"] == "exit code"
    ]
    assert exit_tests == [
        {"command": "start-test", "expected": "0", "channel": "exit code"}
    ]
    exit_result = updates[updates.index(exit_tests[0]) + 1]
    assert exit_result["generated"] == "3"


@pytest.mark.parametrize("language", ["c"])
def test_signal_in_main_testcase_is_runtime_error(
    language: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig, "echo", language, tmp_path, "one.tson", "crash-after-output"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    exit_tests = [
        x for x in updates.find_all("start-test") if x["channel"] == "exit code"
    ]
    assert exit_tests == [
        {"command": "start-test", "expected": "0", "channel": "exit code"}
    ]
    exit_result = updates[updates.index(exit_tests[0]) + 1]
    assert exit_result["generated"] == "-11"
    assert exit_result["status"]["enum"] == "runtime error"


@pytest.mark.parametrize(
    "language,submission", [("bash", "grep-no-match"), ("python", "exit-after-output")]
)
def test_nonzero_exit_in_main_testcase_is_no_crash(
    language: str, submission: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig, "echo", language, tmp_path, "one.tson", submission
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"]
    assert not [
        x for x in updates.find_all("start-test") if x["channel"] == "exit code"
    ]


@pytest.mark.parametrize("language", ["bash"])
@pytest.mark.parametrize(
    "suite", ["nonzero-status-last.yaml", "nonzero-status-first.yaml"]
)
def test_nonzero_status_in_bash_function_testcase_is_no_crash(
    language: str, suite: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig, "echo-function", language, tmp_path, suite, "nonzero-status"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct", "correct"]
    assert not [
        x for x in updates.find_all("start-test") if x["channel"] == "exit code"
    ]


@pytest.mark.parametrize("language", ["bash"])
def test_nonzero_status_in_bash_function_testcase_checks_exit_code(
    language: str, tmp_path: Path, pytestconfig: pytest.Config
):
    conf = configuration(
        pytestconfig,
        "echo-function",
        language,
        tmp_path,
        "nonzero-status-exit-code.yaml",
        "nonzero-status",
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct", "correct"]
    exit_tests = [
        x for x in updates.find_all("start-test") if x["channel"] == "exit code"
    ]
    assert exit_tests == [
        {"command": "start-test", "expected": "1", "channel": "exit code"}
    ]
    exit_result = updates[updates.index(exit_tests[0]) + 1]
    assert exit_result["generated"] == "1"


def test_crashing_oracle_only_fails_its_own_testcase(
    tmp_path: Path, pytestconfig: pytest.Config, mocker: MockerFixture
):
    original = text.evaluate_text
    calls = []

    def crash_on_first_call(*args, **kwargs):
        calls.append(args)
        if len(calls) == 1:
            raise RuntimeError("oracle bug")
        return original(*args, **kwargs)

    mocker.patch("tested.oracles.text.evaluate_text", side_effect=crash_on_first_call)
    conf = configuration(
        pytestconfig, "echo", "python", tmp_path, "two.tson", "correct"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["internal error", "correct"]
    crashed, judged = updates.find_all("close-test")
    assert crashed["generated"] == ""
    assert judged["generated"] == "input-2\n"
    educator = [
        m["message"]
        for m in updates.find_all("append-message")
        if isinstance(m["message"], dict) and m["message"]["permission"] == "educator"
    ]
    assert [m["format"] for m in educator] == ["code", "code"]
    assert "RuntimeError: oracle bug" in educator[0]["description"]
    assert educator[1]["description"] == "input-1\n"
    human = get_i18n_string("oracles.programmed.student.default")
    assert human in [
        u["status"]["human"]
        for u in updates
        if u.get("status", {}).get("enum") == "internal error"
    ]
