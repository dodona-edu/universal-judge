"""
Python executions run as forks of one process (tested.judge.forking). A fork has to give
what a new process gives.
"""

import errno
import os
import py_compile
import socket
import sys
import textwrap
import time
from pathlib import Path

import pytest
from pytest_mock import MockerFixture

from tested.judge import execution
from tested.judge.forking import (
    GRACE_PERIOD,
    ExecutionLostError,
    ForkServer,
    ForkServerError,
)
from tested.judge.utils import BaseExecutionResult, run_command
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
    "uncaught exception in exit work": (
        """
        import atexit, sys
        def last():
            print(sys.last_exc, sys.last_type, sys.last_value, sys.last_traceback.tb_lineno)
        atexit.register(last)
        1 / 0
        """,
        "",
        [],
    ),
    "keyboard interrupt": ("raise KeyboardInterrupt", "", []),
    "exception hook that raises": (
        """
        import sys
        def hook(*args):
            print(sys.exc_info())
            raise RuntimeError("in the hook")
        sys.excepthook = hook
        1 / 0
        """,
        "",
        [],
    ),
    "how it was started": (
        """
        import os, sys
        print(sys.argv, sys.orig_argv, sys.path[0] == os.getcwd())
        print(sorted((name, type(value).__name__) for name, value in globals().items()))
        print(__name__, __file__, __loader__.name, __loader__.path)
        print(sys.modules["__main__"].__dict__ is globals())
        print(sorted(os.listdir("/dev/fd")))
        import helper
        """,
        "",
        ["a b", "c"],
    ),
    "streams": (
        """
        import sys
        for s in (sys.stdin, sys.stdout, sys.stderr, sys.__stdout__):
            print(s, s.buffer, s.errors, s.line_buffering, s.write_through, s.isatty())
        print(repr(sys.stdin.read()))
        """,
        "a\r\nb\rc\n",
        [],
    ),
    "text that is not ASCII": ("print(input())", "één ∀\n", []),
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
    "input that is read after closing its output": (
        """
        import os, sys
        os.close(1)
        os.close(2)
        sys.exit(0 if len(sys.stdin.read()) == 1_000_000 else 3)
        """,
        "x" * 1_000_000,
        [],
    ),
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
    "time limit": ("import time\nprint('one\\rtwo')\ntime.sleep(30)", "", []),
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
    file = compiled(tmp_path, source)
    timeout = 1 if "time limit" in program else 30
    command = Python().execution(tmp_path, file, arguments)

    expected = run_command(tmp_path, timeout, command, stdin)
    actual = fork_server.run(tmp_path, timeout, file, arguments, stdin)

    assert actual == expected


def compiled(directory: Path, source: str) -> str:
    (directory / "execution.py").write_text(textwrap.dedent(source) + "\n")
    py_compile.compile(
        str(directory / "execution.py"),
        cfile=str(directory / "execution.pyc"),
        doraise=True,
    )
    return "execution.pyc"


@pytest.fixture
def own_fork_server():
    command = Python().fork_server()
    assert command is not None
    server = ForkServer(command)
    yield server
    server.close()


def test_server_that_does_not_start_runs_nothing(tmp_path: Path):
    server = ForkServer([sys.executable, "-c", "pass"])
    try:
        with pytest.raises(ForkServerError):
            server.run(tmp_path, 30, "execution.pyc", [], "")
    finally:
        server.close()


def test_server_that_does_not_answer_holds_the_judge_until_the_time_limit(
    tmp_path: Path,
):
    ready_and_silent = (
        "import socket, sys, time\n"
        "connection = socket.socket(fileno=int(sys.argv[1]))\n"
        "connection.sendall(bytes(4))\n"
        "time.sleep(30)"
    )
    start = time.monotonic()
    server = ForkServer([sys.executable, "-c", ready_and_silent])
    try:
        result = server.run(tmp_path, 0.5, "execution.pyc", [], "")
    finally:
        server.close()

    assert result == BaseExecutionResult("", "", 0, timeout=True, memory=False)
    assert time.monotonic() - start < 0.5 + GRACE_PERIOD


def test_server_that_cannot_be_signalled_through_its_group_is_killed(
    tmp_path: Path, mocker: MockerFixture
):
    mocker.patch("os.killpg", side_effect=PermissionError)
    start = time.monotonic()
    server = ForkServer([sys.executable, "-c", "import time\ntime.sleep(30)"])
    try:
        with pytest.raises(ForkServerError):
            server.run(tmp_path, 0.5, "execution.pyc", [], "")
    finally:
        server.close()

    assert time.monotonic() - start < 0.5 + 2 * GRACE_PERIOD


def test_answers_that_arrive_in_parts_are_read(tmp_path: Path):
    answers_in_parts = """
        import os, socket, sys, time
        connection = socket.socket(fileno=int(sys.argv[1]))
        def send(number):
            data = number.to_bytes(4, "little", signed=True)
            connection.sendall(data[:1])
            time.sleep(0.05)
            connection.sendall(data[1:])
        send(0)
        _, fds, _, _ = socket.recv_fds(connection, 4096, 3)
        for fd in fds:
            os.close(fd)
        send(os.getpid())
        send(3)
        connection.recv(1)
        """
    server = ForkServer([sys.executable, "-c", textwrap.dedent(answers_in_parts)])
    try:
        result = server.run(tmp_path, 30, "execution.pyc", [], "")
    finally:
        server.close()

    assert result == BaseExecutionResult("", "", 3, timeout=False, memory=False)


def test_server_that_its_fork_stops_is_retired_at_the_time_limit(
    own_fork_server: ForkServer, tmp_path: Path
):
    stops_the_server = """
        import os, signal
        print("before", flush=True)
        os.kill(os.getppid(), signal.SIGSTOP)
        """
    file = compiled(tmp_path, stops_the_server)
    start = time.monotonic()

    result = own_fork_server.run(tmp_path, 0.5, file, [], "")

    assert result == BaseExecutionResult("before\n", "", 0, timeout=True, memory=False)
    assert time.monotonic() - start < 0.5 + 2 * GRACE_PERIOD
    with pytest.raises(ForkServerError):
        own_fork_server.run(tmp_path, 30, file, [], "")


def test_execution_of_which_the_exit_code_is_lost_ran_once(
    own_fork_server: ForkServer, tmp_path: Path
):
    kills_the_server = """
        import os, signal
        with open("ran", "a") as file:
            file.write("x")
        os.kill(os.getppid(), signal.SIGKILL)
        """
    file = compiled(tmp_path, kills_the_server)

    with pytest.raises(ExecutionLostError):
        own_fork_server.run(tmp_path, 30, file, [], "")

    assert (tmp_path / "ran").read_text() == "x"
    with pytest.raises(ForkServerError):
        own_fork_server.run(tmp_path, 30, file, [], "")


def test_pipe_that_cannot_be_made_leaves_no_open_descriptors(
    own_fork_server: ForkServer, tmp_path: Path, mocker: MockerFixture
):
    file = compiled(tmp_path, "print('hello')")
    own_fork_server.run(tmp_path, 30, file, [], "")
    open_before = os.listdir("/dev/fd")
    pipe = os.pipe
    mocker.patch("os.pipe", side_effect=[pipe(), OSError(errno.EMFILE, "too many")])

    with pytest.raises(ForkServerError):
        own_fork_server.run(tmp_path, 30, file, [], "")

    assert os.listdir("/dev/fd") == open_before


def test_request_that_arrives_in_parts_is_run(
    own_fork_server: ForkServer, tmp_path: Path, mocker: MockerFixture
):
    def send_in_parts(connection: socket.socket, buffers: list[bytes], fds: list[int]):
        (request,) = buffers
        send_fds(connection, [request[:2]], fds)
        time.sleep(0.1)
        connection.sendall(request[2:9])
        time.sleep(0.1)
        connection.sendall(request[9:])

    send_fds = socket.send_fds
    mocker.patch("socket.send_fds", side_effect=send_in_parts)
    file = compiled(tmp_path, "import sys\nprint(sys.argv[1:])")

    result = own_fork_server.run(tmp_path, 30, file, ["a", "b"], "")

    assert result.stdout == "['a', 'b']\n"


def test_request_without_all_descriptors_starts_no_fork(
    own_fork_server: ForkServer, tmp_path: Path, mocker: MockerFixture
):
    send_fds = socket.send_fds
    mocker.patch(
        "socket.send_fds",
        side_effect=lambda connection, buffers, fds: send_fds(
            connection, buffers, fds[:2]
        ),
    )
    file = compiled(tmp_path, "open('ran', 'w').close()")

    with pytest.raises(ForkServerError):
        own_fork_server.run(tmp_path, 30, file, [], "")

    assert not (tmp_path / "ran").exists()


def judge_echo(
    tmp_path: Path, pytestconfig: pytest.Config, suite: str, options: dict | None = None
) -> list[str]:
    conf = configuration(
        pytestconfig, "echo", "python", tmp_path, suite, "correct", options
    )
    result = execute_config(conf)
    return assert_valid_output(result, pytestconfig).find_status_enum()


def test_units_run_as_forks_from_three_units(
    tmp_path: Path, pytestconfig: pytest.Config, mocker: MockerFixture
):
    run = mocker.spy(ForkServer, "_run")

    statuses = judge_echo(tmp_path, pytestconfig, "three-contexts-stdin.yaml")

    assert statuses == ["correct"] * 3
    assert run.call_count == 3


def test_units_run_as_new_processes_below_three_units(
    tmp_path: Path, pytestconfig: pytest.Config, mocker: MockerFixture
):
    start = mocker.spy(ForkServer, "__init__")

    statuses = judge_echo(tmp_path, pytestconfig, "two-contexts-stdin.yaml")

    assert statuses == ["correct"] * 2
    assert start.call_count == 0


def test_units_run_as_new_processes_in_parallel(
    tmp_path: Path, pytestconfig: pytest.Config, mocker: MockerFixture
):
    start = mocker.spy(ForkServer, "__init__")

    statuses = judge_echo(
        tmp_path,
        pytestconfig,
        "three-contexts-stdin.yaml",
        {"options": {"parallel": True}},
    )

    assert statuses == ["correct"] * 3
    assert start.call_count == 0


def test_units_run_as_new_processes_when_the_server_starts_none(
    tmp_path: Path, pytestconfig: pytest.Config, mocker: MockerFixture
):
    run = mocker.patch.object(ForkServer, "_run", side_effect=ForkServerError)

    statuses = judge_echo(tmp_path, pytestconfig, "three-contexts-stdin.yaml")

    assert statuses == ["correct"] * 3
    assert run.call_count == 1


def test_unit_that_the_server_lost_is_not_run_again(
    tmp_path: Path, pytestconfig: pytest.Config, mocker: MockerFixture
):
    mocker.patch.object(ForkServer, "_run", side_effect=ExecutionLostError)
    new_process = mocker.spy(execution, "run_command")

    statuses = judge_echo(tmp_path, pytestconfig, "three-contexts-stdin.yaml")

    assert statuses == ["internal error", "correct", "correct"]
    assert new_process.call_count == 2
