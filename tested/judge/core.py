import logging
import shutil
import time
from concurrent.futures import ThreadPoolExecutor
from contextlib import AbstractContextManager, closing, nullcontext
from functools import partial
from pathlib import Path

from attrs import evolve

from tested.configs import Bundle
from tested.dodona import (
    AppendMessage,
    CloseContext,
    CloseJudgement,
    CloseTab,
    LinkedFile,
    Metadata,
    StartContext,
    StartJudgement,
    StartTab,
    Status,
    StatusMessage,
    report_update,
)
from tested.features import is_supported
from tested.internationalization import get_i18n_string, set_locale
from tested.judge.collector import OutputManager
from tested.judge.compilation import precompile
from tested.judge.evaluation import (
    add_not_executed_context,
    evaluate_context_results,
    terminate,
)
from tested.judge.execution import (
    ExecutionResult,
    compile_unit,
    execute_unit,
    set_up_unit,
)
from tested.judge.forking import ForkServer
from tested.judge.linter import run_linter
from tested.judge.planning import (
    CompilationResult,
    ExecutionPlan,
    PlannedContext,
    PlannedExecutionUnit,
    PlanStrategy,
    all_units_compile_same_code,
    plan_test_suite,
)
from tested.judge.utils import copy_from_paths_to_path
from tested.languages.conventionalize import submission_file
from tested.languages.generation import (
    generate_execution,
    generate_selector,
    generate_statement,
)
from tested.serialisation import Statement
from tested.testsuite import LanguageLiterals, MainInput, TextData

_logger = logging.getLogger(__name__)


def _should_fall_back_to_unit_compilation(
    bundle: Bundle,
    compilation_results: CompilationResult,
    units: list[PlannedExecutionUnit],
) -> bool:
    return (
        compilation_results.status != Status.CORRECT
        and bundle.config.options.allow_fallback
        and not all_units_compile_same_code(units, bundle.config.programming_language)
    )


def _should_stop_after_precompilation(
    bundle: Bundle,
    compilation_results: CompilationResult,
    units: list[PlannedExecutionUnit],
) -> bool:
    if compilation_results.status == Status.CORRECT:
        return False
    if compilation_results.status in (
        Status.TIME_LIMIT_EXCEEDED,
        Status.MEMORY_LIMIT_EXCEEDED,
    ):
        return True
    return not _should_fall_back_to_unit_compilation(bundle, compilation_results, units)


def _report_failed_precompilation(
    bundle: Bundle, collector: OutputManager, results: CompilationResult
):
    assert results.status != Status.CORRECT
    collector.add_messages(results.messages)
    collector.add_compiler_annotations(results.annotations)
    terminate(
        bundle,
        collector,
        StatusMessage(
            enum=results.status,
            human=get_i18n_string("judge.core.invalid.source-code"),
        ),
    )


def judge(bundle: Bundle):
    """
    Evaluate a solution for an exercise. Execute the tests present in the
    test suite. The result (the judgment) is sent to stdout, so Dodona can pick it
    up.

    The current strategy for executing is as follows:

    1. Convert all contexts into as little units as possible.
    2. Attempt to precompile everything.
       a. If this succeeds, go to 4.
       b. If this fails and compiling per unit can help, go to 3.
       c. Otherwise, report the compiler output once and stop.
    3. Convert contexts into "tab-level" units.
    4. For each execution unit:
       a. Compile if necessary (only after 3)
       b. Execute the unit.
       c. Process the results.

    :param bundle: The configuration bundle.
    """
    # Begin by checking if the given test suite is executable in this language.
    _logger.info("Checking supported features...")
    set_locale(bundle.config.natural_language)
    if messages := is_supported(bundle.language):
        report_update(bundle.out, StartJudgement())
        for message in messages:
            report_update(bundle.out, AppendMessage(message=message))
        report_update(
            bundle.out,
            CloseJudgement(
                accepted=False,
                status=StatusMessage(
                    enum=Status.INTERNAL_ERROR,
                    human=get_i18n_string("judge.core.unsupported.language"),
                ),
            ),
        )
        _logger.info("Required features not supported.")
        return  # Not all required features are supported.

    # Do the set-up for the judgement.
    collector = OutputManager(bundle.out)
    collector.add(StartJudgement())
    max_time = float(bundle.config.time_limit) * 0.9
    start = time.perf_counter()

    # Run the linter.
    # TODO: do this in parallel
    run_linter(bundle, collector, max_time)
    if time.perf_counter() - start > max_time:
        terminate(bundle, collector, Status.TIME_LIMIT_EXCEEDED)
        return

    planned_units = plan_test_suite(bundle, strategy=PlanStrategy.OPTIMAL)

    # Attempt to precompile everything.
    common_dir, dependencies = _prepare_common_directory(bundle)
    execution_files = _generate_execution_files(bundle, planned_units, common_dir)
    if bundle.language.needs_selector():
        _logger.debug("Generating selector.")
        selector = generate_selector(
            bundle, common_dir, [unit.name for unit in planned_units]
        )
        execution_files.append(selector)
    else:
        selector = None

    # Create an execution plan.
    plan = ExecutionPlan(
        units=planned_units,
        common_directory=common_dir,
        files=dependencies + execution_files,
        selector=selector,
        max_time=max_time,
        start_time=start,
    )

    _logger.debug("Attempting precompilation")
    compilation_results = precompile(bundle, plan)

    if _should_stop_after_precompilation(bundle, compilation_results, planned_units):
        _report_failed_precompilation(bundle, collector, compilation_results)
        return

    if _should_fall_back_to_unit_compilation(
        bundle, compilation_results, planned_units
    ):
        _logger.warning("Precompilation failed. Falling back to unit compilation.")
        planned_units = plan_test_suite(bundle, strategy=PlanStrategy.TAB)
        plan.units = planned_units
        plan.files = dependencies + _generate_execution_files(
            bundle, planned_units, common_dir
        )
        compilation_results = None

    _logger.info("Starting execution")

    if bundle.config.options.parallel:
        max_workers = None
    else:
        max_workers = 1

    _logger.debug("Executing with %s workers", max_workers)

    with (
        _fork_server(bundle, plan.units) as fork_server,
        ThreadPoolExecutor(max_workers=max_workers) as executor,
    ):
        _process_one_unit = partial(
            _execute_one_unit,
            bundle,
            plan,
            compilation_results,
            fork_server=fork_server,
        )
        # Outlast the processes' deadline, so a process that timed out is collected first.
        remaining_time = plan.remaining_time() + float(bundle.config.time_limit) * 0.05
        results = executor.map(
            _process_one_unit, range(len(plan.units)), timeout=remaining_time
        )
        try:
            currently_open_tab = -1
            for i, (
                local_compilation_results,
                execution_result,
                execution_dir,
            ) in enumerate(results):
                planned_unit = plan.units[i]
                _logger.debug("Processing results for execution unit %s", i)
                result_status, currently_open_tab = _process_results(
                    bundle=bundle,
                    unit=planned_unit,
                    execution_result=execution_result,
                    execution_dir=execution_dir,
                    compilation_results=local_compilation_results,
                    collector=collector,
                    currently_open_tab=currently_open_tab,
                )

                if result_status is not None and result_status in (
                    Status.TIME_LIMIT_EXCEEDED,
                    Status.MEMORY_LIMIT_EXCEEDED,
                    Status.OUTPUT_LIMIT_EXCEEDED,
                ):
                    del results
                    terminate(bundle, collector, result_status)
                    return
        except TimeoutError:
            terminate(bundle, collector, Status.TIME_LIMIT_EXCEEDED)
            return

    # Close the last tab.
    terminate(bundle, collector, Status.CORRECT)


# Starting a fork server costs about as much as it saves on two or three executions.
FORK_SERVER_MINIMUM_UNITS = 3


def _fork_server(
    bundle: Bundle, units: list[PlannedExecutionUnit]
) -> AbstractContextManager[ForkServer | None]:
    """
    A fork server to execute these units with, if the language has one. The server runs
    one execution at a time, so there is none when the units run in parallel.
    """
    command = bundle.language.fork_server()
    if (
        command is None
        or bundle.config.options.parallel
        or len(units) < FORK_SERVER_MINIMUM_UNITS
    ):
        return nullcontext()
    try:
        return closing(ForkServer(command))
    except OSError:
        _logger.warning("Could not start the fork server.", exc_info=True)
        return nullcontext()


def _execute_one_unit(
    bundle: Bundle,
    plan: ExecutionPlan,
    compilation_results: CompilationResult | None,
    index: int,
    fork_server: ForkServer | None,
) -> tuple[CompilationResult, ExecutionResult | None, Path]:
    planned_unit = plan.units[index]
    # Prepare the unit.
    execution_dir, dependencies = set_up_unit(bundle, plan, index)

    # If compilation is necessary, do it.
    if compilation_results is None:
        local_compilation_results, dependencies = compile_unit(
            bundle, plan, index, execution_dir, dependencies
        )
    else:
        local_compilation_results = evolve(compilation_results)

    # Execute the unit.
    if local_compilation_results.status == Status.CORRECT:
        remaining_time = plan.remaining_time()
        execution_result_or_status = execute_unit(
            bundle,
            planned_unit,
            execution_dir,
            dependencies,
            remaining_time,
            fork_server,
        )
        if isinstance(execution_result_or_status, Status):
            local_compilation_results.status = execution_result_or_status
            execution_result = None
        else:
            execution_result = execution_result_or_status
    else:
        execution_result = None

    return local_compilation_results, execution_result, execution_dir


def _prepare_common_directory(bundle: Bundle) -> tuple[Path, list[str]]:
    """
    Create the common directory and copy the language dependencies and the
    submission into it.
    """
    dependencies = bundle.language.initial_dependencies()
    bundle.config.tested_directory.mkdir()
    common_dir = bundle.config.tested_directory / "common"
    common_dir.mkdir()

    _logger.debug("Preparing common directory %s", common_dir)

    # Copy dependencies
    dependency_paths = bundle.language.path_to_dependencies()
    copy_from_paths_to_path(dependency_paths, dependencies, common_dir)

    # Copy the submission file.
    submission = submission_file(bundle.language)
    solution_path = common_dir / submission
    shutil.copy2(bundle.config.source, solution_path)
    dependencies.append(submission)

    # Allow modifications of the submission file.
    bundle.language.modify_solution(solution_path)

    return common_dir, dependencies


def _generate_execution_files(
    bundle: Bundle, units: list[PlannedExecutionUnit], destination: Path
) -> list[str]:
    """
    Generate the execution files for the given units and copy the oracles they
    need.
    """
    files = []
    # Generate the files for each execution.
    for execution_unit in units:
        _logger.debug("Generating file for execution %s", execution_unit.name)
        generated, evaluators = generate_execution(
            bundle=bundle, destination=destination, execution_unit=execution_unit
        )

        # Copy functions to the directory.
        for evaluator in evaluators:
            # Units can share an oracle; a duplicate would clash when hardlinked.
            if evaluator in files:
                continue
            source = Path(bundle.config.resources) / evaluator
            _logger.debug("Copying oracle from %s to %s", source, destination)
            shutil.copy2(source, destination)
            files.append(evaluator)

        files.append(generated)

    return files


def _process_results(
    bundle: Bundle,
    collector: OutputManager,
    unit: PlannedExecutionUnit,
    compilation_results: CompilationResult,
    execution_result: ExecutionResult | None,
    execution_dir: Path,
    currently_open_tab: int,
) -> tuple[Status | None, int]:
    if execution_result:
        context_results = execution_result.to_context_results()
    else:
        context_results = [None] * len(unit.contexts)

    for index, planned in enumerate(unit.contexts):
        if currently_open_tab < planned.tab_index:
            # Close the previous tab if necessary.
            if collector.open_stack[-1] == "tab":
                collector.add(CloseTab(), currently_open_tab)
            currently_open_tab = currently_open_tab + 1
            tab = bundle.suite.tabs[currently_open_tab]
            collector.add(StartTab(title=tab.name, hidden=tab.hidden))

        # A crash or early exit leaves fewer results than planned contexts.
        if index >= len(context_results):
            add_not_executed_context(
                bundle, collector, planned.context, planned.context_index
            )
            continue

        # Handle the contexts.
        collector.add(StartContext(description=planned.context.description))

        continue_ = evaluate_context_results(
            bundle,
            context=planned.context,
            exec_results=context_results[index],
            context_dir=execution_dir,
            collector=collector,
            compilation_results=compilation_results,
        )

        if bundle.language.supports_debug_information():
            # TODO: this is currently very Python-specific
            # See if we need a callback to the language modules in the future.
            # TODO: we could probably re-use the "readable_input" function here,
            #       since it only differs a bit.
            meta_statements = []
            meta_stdin = None
            # The debugger replays a main call with its stdin, but cannot pass arguments.
            replayable = True
            for case in planned.context.testcases:
                if case.is_main_testcase():
                    assert isinstance(case.input, MainInput)
                    if case.input.arguments:
                        replayable = False
                    elif isinstance(case.input.stdin, TextData):
                        meta_stdin = case.input.stdin.get_data_as_string(
                            bundle.config.resources
                        )
                    else:
                        # An empty stdin tells Dodona the main call can be replayed.
                        meta_stdin = ""
                elif isinstance(case.input, Statement):
                    stmt = generate_statement(bundle, case.input)
                    meta_statements.append(stmt)
                elif isinstance(case.input, LanguageLiterals):
                    stmt = case.input.get_for(bundle.config.programming_language)
                    meta_statements.append(stmt)
                else:
                    raise AssertionError(f"Found unknown case input type: {case.input}")

            if meta_statements and replayable:
                meta_statements = "\n".join(meta_statements)
            else:
                # Don't add empty statements
                meta_statements = None
            if not replayable:
                meta_stdin = None

            meta_files = _get_meta_files(bundle, planned)

            collector.add(
                CloseContext(
                    data=Metadata(
                        statements=meta_statements,
                        stdin=meta_stdin,
                        files=meta_files,
                    )
                ),
                planned.context_index,
            )
        else:
            # Non-python exercises also support files, even though they don't support debugging.
            meta_files = _get_meta_files(bundle, planned)
            collector.add(
                CloseContext(
                    data=Metadata(
                        statements=None,
                        stdin=None,
                        files=meta_files,
                    )
                ),
                planned.context_index,
            )
        if continue_ in (Status.TIME_LIMIT_EXCEEDED, Status.MEMORY_LIMIT_EXCEEDED):
            return continue_, currently_open_tab

    return None, currently_open_tab


def _get_meta_files(
    bundle: Bundle, planned: PlannedContext
) -> dict[str, LinkedFile] | None:
    meta_files: dict[str, LinkedFile] = {}
    for f in planned.context.get_input_files():
        if f.path is None:
            continue
        display_path = f.get_display_path()

        if display_path is not None:
            meta_files[f.path] = LinkedFile(location="href", content=display_path)
        else:
            contents = f.get_data_as_string(bundle.config.resources)
            meta_files[f.path] = LinkedFile(location="inline", content=contents)

    # Return None if empty, so it is stripped from the output.
    return meta_files or None
