"""
This module decides what and when things are executed.
"""

import time
from enum import Enum, auto
from pathlib import Path
from typing import cast

from attrs import define, field

from tested.configs import Bundle
from tested.dodona import AnnotateCode, Message, Status
from tested.judge.forking import ForkServer
from tested.languages.conventionalize import execution_name
from tested.languages.language import FileFilter
from tested.testsuite import (
    ContentPath,
    Context,
    EmptyChannel,
    ExceptionOutputChannel,
    LanguageSpecificOracle,
    MainInput,
    SupportedLanguage,
)


@define
class CompilationResult:
    status: Status
    messages: list[Message] = field(factory=list)
    annotations: list[AnnotateCode] = field(factory=list)


@define
class PlannedContext:
    """Identifies a context by its position in the test suite."""

    context: Context
    tab_index: int
    context_index: int


@define(frozen=True)
class DynamicallyGeneratedFile:
    path: str
    content: ContentPath | str


@define
class PlannedExecutionUnit:
    """
    Planned contexts are grouped together in series of executions. Each execution
    consists of the contexts that can be executed together in one go.
    """

    contexts: list[PlannedContext]
    # The name of this execution, conventionalized for the language.
    name: str
    # Which position in the execution plan this execution has.
    index: int

    def get_stdin(self, resources: Path) -> str:
        potential = [c.context.get_stdin(resources) for c in self.contexts]
        return "".join(p for p in potential if p)

    def has_main_testcase(self) -> bool:
        return self.contexts[0].context.has_main_testcase()

    def has_exit_testcase(self) -> bool:
        return self.contexts[-1].context.has_exit_testcase()

    def has_strict_workdir(self) -> bool:
        return any(context.context.has_strict_workdir() for context in self.contexts)

    def get_dynamically_generated_files(self) -> list[DynamicallyGeneratedFile]:
        generated_files = set()
        uses_strict_workdir = self.has_strict_workdir()

        for context in self.contexts:
            for testcase in context.context.testcases:
                for input_file in testcase.input_files:
                    if (
                        uses_strict_workdir or input_file.is_dynamically_generated()
                    ) and input_file.path is not None:
                        generated_files.add(
                            DynamicallyGeneratedFile(
                                path=input_file.path,
                                content=input_file.content,
                            )
                        )

        return sorted(
            generated_files,
            key=lambda f: (
                f.path,
                f.content.path if isinstance(f.content, ContentPath) else f.content,
            ),
        )


@define
class ExecutionPlan:
    units: list[PlannedExecutionUnit]
    common_directory: Path  # The folder in which we will execute.
    selector: str | None

    # When the execution has started
    max_time: float
    start_time: float

    # Stuff that is set after the plan has been made.
    files: list[str] | FileFilter  # The files we need for execution.
    # Runs the executions, if the language has one and it is worth starting.
    fork_server: ForkServer | None = None

    def remaining_time(self) -> float:
        return self.max_time - (time.perf_counter() - self.start_time)


class PlanStrategy(Enum):
    OPTIMAL = auto()
    TAB = auto()
    CONTEXT = auto()


def _flattened_contexts_to_units(
    flattened_contexts: list[PlannedContext],
) -> list[list[PlannedContext]]:
    """
    Transform a flat list of contexts into a list of execution units.

    This function attempts to produce as few execution units as possible.
    Contexts are split into a new execution unit whenever there is a "conflict".
    """
    contexts_per_unit = []
    current_unit_contexts = []

    # Track files for the current execution unit.
    current_input_files: dict[str, ContentPath | str] = {}
    current_output_files: set[str] = set()  # These are paths

    for planned in flattened_contexts:
        strict = planned.context.has_strict_workdir()

        planned_input_files = {
            f.path: f.content
            for f in planned.context.get_input_files()
            if f.path and (strict or f.is_dynamically_generated())
        }

        planned_output_files = [
            planned_output_file.path
            for planned_output_file in planned.context.get_output_files()
            if planned_output_file.path
        ]

        current_unit_is_strict = any(
            c.context.has_strict_workdir() for c in current_unit_contexts
        )
        # If this unit is strict but the others not, or the other way around, also start a new context.
        has_strictness_conflict = strict != current_unit_is_strict

        # If any context wants the same input file with different content, we have a conflict.
        has_input_file_conflict = planned_input_files != current_input_files

        # If any context wants an output file in the same location, we have a conflict.
        has_output_conflict = any(
            path in current_output_files for path in planned_output_files
        )

        # If any context has stdin, we have a conflict.
        has_stdin_conflict = (
            planned.context.has_main_testcase()
            and cast(MainInput, planned.context.testcases[0].input).stdin
            != EmptyChannel.NONE
        )

        if (
            has_strictness_conflict
            or has_input_file_conflict
            or has_stdin_conflict
            or has_output_conflict
        ):
            if current_unit_contexts:
                contexts_per_unit.append(current_unit_contexts)
            current_unit_contexts = []
            current_input_files.clear()
            current_output_files.clear()

        current_unit_contexts.append(planned)
        current_input_files.update(planned_input_files)
        current_output_files.update(planned_output_files)

        # If any context checks the exit code, we have a conflict in the next context.
        if planned.context.has_exit_testcase():
            contexts_per_unit.append(current_unit_contexts)
            current_unit_contexts = []
            current_input_files.clear()
            current_output_files.clear()

    if current_unit_contexts:
        contexts_per_unit.append(current_unit_contexts)

    return contexts_per_unit


def all_units_compile_same_code(
    units: list[PlannedExecutionUnit], language: SupportedLanguage
) -> bool:
    """
    Check if splitting the units cannot isolate an error in the submission: every
    testcase is the main call and no context has `before` or `after` code or a
    language-specific exception oracle for the language. The units then differ only
    in teacher data (the main-call arguments).
    """
    for unit in units:
        for planned in unit.contexts:
            context = planned.context
            if language in context.before or language in context.after:
                return False
            for testcase in context.testcases:
                if not testcase.is_main_testcase():
                    return False
                exception = testcase.output.exception
                if isinstance(exception, ExceptionOutputChannel) and isinstance(
                    exception.oracle, LanguageSpecificOracle
                ):
                    return False
    return True


def plan_test_suite(
    bundle: Bundle, strategy: PlanStrategy
) -> list[PlannedExecutionUnit]:
    """
    Transform a test suite into a list of execution units.

    :param strategy: Which strategy to follow when planning the units.
    :param bundle: The configuration
    :return: A list of planned execution units.
    """

    # First, flatten all contexts into a single list.
    if strategy == PlanStrategy.OPTIMAL:
        flattened_contexts = []
        for t, tab in enumerate(bundle.suite.tabs):
            for c, context in enumerate(tab.contexts):
                flattened_contexts.append(
                    PlannedContext(context=context, tab_index=t, context_index=c)
                )
        flattened_contexts_list = [flattened_contexts]
    elif strategy == PlanStrategy.TAB:
        flattened_contexts_list = []
        for t, tab in enumerate(bundle.suite.tabs):
            flattened_contexts = []
            for c, context in enumerate(tab.contexts):
                flattened_contexts.append(
                    PlannedContext(context=context, tab_index=t, context_index=c)
                )
            flattened_contexts_list.append(flattened_contexts)
    else:
        assert strategy == PlanStrategy.CONTEXT
        flattened_contexts_list = []
        for t, tab in enumerate(bundle.suite.tabs):
            for c, context in enumerate(tab.contexts):
                flattened_contexts = [
                    PlannedContext(context=context, tab_index=t, context_index=c)
                ]
                flattened_contexts_list.append(flattened_contexts)

    flattened_units = []
    for flattened_contexts in flattened_contexts_list:
        for contexts in _flattened_contexts_to_units(flattened_contexts):
            flattened_units.append(
                PlannedExecutionUnit(
                    contexts=contexts,
                    name=execution_name(bundle.language, len(flattened_units)),
                    index=len(flattened_units),
                )
            )

    return flattened_units
