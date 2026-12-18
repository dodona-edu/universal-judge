"""
Python executions run as forks of one process (tested.judge.forking). A fork has to give
what a new process gives.
"""

import os
import py_compile
import sys
import textwrap
from pathlib import Path

import pytest
from pytest_mock import MockerFixture

from tested.judge.forking import ForkServer, ForkServerError
from tested.judge.utils import run_command
from tested.languages.python.config import Python
from tests.manual_utils import assert_valid_output, configuration, execute_config

pytestmark = [
    pytest.mark.python,
    pytest.mark.skipif(not hasattr(os, "fork"), reason="needs fork"),
]

# Per program: its source, its stdin and its arguments.
PROGRAMS = {
    "stdin and stdout": (
        """
        import sys
        for line in sys.stdin:
            print(line.upper(), end="")
        sys.stderr.write("done")
        """,
        "a\nb\nc",
        [],
    ),
    "stdin runs out": ("print(input())\nprint(input())", "one\n", []),
    "exit code": ("import sys\nprint('before')\nsys.exit(3)", "", []),
    "exit message": ("import sys\nsys.exit('message')", "", []),
    "os._exit": ("import os, sys\nsys.stdout.write('kept')\nos._exit(7)", "", []),
    "uncaught exception": (
        """
        def f():
            try:
                return 1 / 0
            except Exception as e:
                raise ValueError("second") from e
        f()
        """,
        "",
        [],
    ),
    "keyboard interrupt": ("raise KeyboardInterrupt", "", []),
    "how it was started": (
        """
        import os, sys
        print(sys.argv, __name__, __file__, sys.path[0] == os.getcwd())
        print(sys.modules["__main__"].__dict__ is globals())
        import helper
        """,
        "",
        ["a b", "c"],
    ),
    "streams": (
        """
        import sys
        for s in (sys.stdin, sys.stdout, sys.stderr):
            print(s.encoding, s.errors, s.line_buffering, s.write_through)
            print(type(s.buffer).__name__, s.isatty())
        """,
        "",
        [],
    ),
    "inherited stdin": ("import sys\nprint(sys.stdin.isatty())", None, []),
    "bytes that are no text": (
        """
        import sys
        sys.stdout.buffer.write(b"a\\xff\\xfeb\\r\\nc\\rd")
        sys.stderr.write("\\udcff")
        """,
        "",
        [],
    ),
    "large input and output": (
        """
        import sys
        data = sys.stdin.read()
        sys.stdout.write(data)
        sys.stderr.write(data)
        """,
        "x\n" * 500_000,
        [],
    ),
    "input that is not read": ("print('done')", "x" * 1_000_000, []),
    "work at exit": (
        """
        import atexit, threading, time
        atexit.register(lambda: print("at exit"))
        threading.Thread(target=lambda: (time.sleep(0.1), print("thread"))).start()
        print("main")
        """,
        "",
        [],
    ),
    "killed": (
        """
        import os, signal
        print("before", flush=True)
        os.kill(os.getpid(), signal.SIGKILL)
        """,
        "",
        [],
    ),
    "time limit": ("import time\nprint('started')\ntime.sleep(30)", "", []),
    "time limit after closing its output": (
        "import os, time\nos.close(1)\nos.close(2)\ntime.sleep(30)",
        "",
        [],
    ),
}


@pytest.fixture(scope="module")
def fork_server():
    command = Python().fork_server()
    assert command is not None
    server = ForkServer(command)
    yield server
    server.close()


@pytest.mark.parametrize("program", PROGRAMS)
def test_fork_gives_what_a_new_process_gives(
    program: str, fork_server: ForkServer, tmp_path: Path
):
    source, stdin, arguments = PROGRAMS[program]
    (tmp_path / "helper.py").write_text("print('helper imported')\n")
    (tmp_path / "execution.py").write_text(textwrap.dedent(source) + "\n")
    py_compile.compile(
        str(tmp_path / "execution.py"),
        cfile=str(tmp_path / "execution.pyc"),
        doraise=True,
    )
    timeout = 1 if "time limit" in program else 30
    command = Python().execution(tmp_path, "execution.pyc", arguments)

    expected = run_command(tmp_path, timeout, command, stdin)
    actual = fork_server.run(tmp_path, timeout, "execution.pyc", arguments, stdin)

    assert actual == expected


def test_fork_server_that_stopped_does_not_answer(tmp_path: Path):
    server = ForkServer([sys.executable, "-c", "pass"])
    try:
        with pytest.raises(ForkServerError):
            server.run(tmp_path, 30, "execution.pyc", [], "")
    finally:
        server.close()


def test_units_run_as_forks_from_three_units(
    tmp_path: Path, pytestconfig: pytest.Config, mocker: MockerFixture
):
    run = mocker.spy(ForkServer, "run")
    conf = configuration(
        pytestconfig, "echo", "python", tmp_path, "three-contexts-stdin.yaml", "correct"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"] * 3
    assert run.call_count == 3


def test_units_run_as_new_processes_below_three_units(
    tmp_path: Path, pytestconfig: pytest.Config, mocker: MockerFixture
):
    start = mocker.spy(ForkServer, "__init__")
    conf = configuration(
        pytestconfig, "echo", "python", tmp_path, "two-contexts-stdin.yaml", "correct"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"] * 2
    assert start.call_count == 0


def test_units_run_as_new_processes_when_the_fork_server_does_not_answer(
    tmp_path: Path, pytestconfig: pytest.Config, mocker: MockerFixture
):
    mocker.patch.object(ForkServer, "_run", side_effect=ForkServerError)
    conf = configuration(
        pytestconfig, "echo", "python", tmp_path, "three-contexts-stdin.yaml", "correct"
    )
    result = execute_config(conf)
    updates = assert_valid_output(result, pytestconfig)
    assert updates.find_status_enum() == ["correct"] * 3
