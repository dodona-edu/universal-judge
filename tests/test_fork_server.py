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
from contextlib import closing
from pathlib import Path
from typing import NamedTuple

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


class Program(NamedTuple):
    source: str
    stdin: str | None = ""
    arguments: tuple[str, ...] = ()
    timeout: float = 30


PROGRAMS = {
    "stdin and stdout": Program(
        """
        import sys
        for line in sys.stdin:
            print(line.upper(), end="")
        sys.stderr.write("done")
        """,
        stdin="a\nb\nc",
    ),
    "stdin runs out": Program("print(input())\nprint(input())", stdin="one\n"),
    "exit code": Program("import sys\nprint('before')\nsys.exit(3)"),
    "exit message": Program("import sys\nsys.exit('message')"),
    "os._exit": Program("import os, sys\nsys.stdout.write('kept')\nos._exit(7)"),
    "uncaught exception": Program(
        """
        import atexit, sys
        def last():
            print(sys.last_exc, sys.last_type, sys.last_value, sys.last_traceback.tb_lineno)
        def f():
            try:
                return 1 / 0
            except Exception as e:
                raise ValueError("second") from e
        atexit.register(last)
        f()
        """
    ),
    "keyboard interrupt": Program("raise KeyboardInterrupt"),
    "exception hook that raises": Program(
        """
        import sys
        def hook(*args):
            print(sys.exc_info())
            raise RuntimeError("in the hook")
        sys.excepthook = hook
        1 / 0
        """
    ),
    "how it was started": Program(
        """
        import os, sys
        print(sys.argv, sys.orig_argv, sys.path[0] == os.getcwd())
        print(sorted((name, type(value).__name__) for name, value in globals().items()))
        print(__name__, __file__, __loader__.name, __loader__.path)
        print(sys.modules["__main__"].__dict__ is globals())
        print(sorted(os.listdir("/dev/fd")))
        import helper
        """,
        arguments=("a b", "c"),
    ),
    "streams": Program(
        """
        import sys
        for s in (sys.stdin, sys.stdout, sys.stderr, sys.__stdout__):
            print(s, s.buffer, s.errors, s.line_buffering, s.write_through, s.isatty())
        print(repr(sys.stdin.read()))
        """,
        stdin="a\r\nb\rc\n",
    ),
    "text that is not ASCII": Program("print(input())", stdin="één ∀\n"),
    "inherited stdin": Program("import sys\nprint(sys.stdin.isatty())", stdin=None),
    "bytes that are no text": Program(
        """
        import sys
        sys.stdout.buffer.write(b"a\\xff\\xfeb\\r\\nc\\rd")
        sys.stderr.write("\\udcff")
        """
    ),
    "large input and output": Program(
        """
        import sys
        data = sys.stdin.read()
        sys.stdout.write(data)
        sys.stderr.write(data)
        """,
        stdin="x\n" * 500_000,
    ),
    "input that is not read": Program("print('done')", stdin="x" * 1_000_000),
    "input that is read after closing its output": Program(
        """
        import os, sys
        os.close(1)
        os.close(2)
        sys.exit(0 if len(sys.stdin.read()) == 1_000_000 else 3)
        """,
        stdin="x" * 1_000_000,
    ),
    "work at exit": Program(
        """
        import atexit, threading, time
        atexit.register(lambda: print("at exit"))
        threading.Thread(target=lambda: (time.sleep(0.1), print("thread"))).start()
        print("main")
        """
    ),
    "killed": Program(
        """
        import os, signal
        print("before", flush=True)
        os.kill(os.getpid(), signal.SIGKILL)
        """
    ),
    "time limit": Program("import time\nprint('one\\rtwo')\ntime.sleep(30)", timeout=1),
    "time limit after closing its output": Program(
        "import os, time\nos.close(1)\nos.close(2)\ntime.sleep(30)", timeout=1
    ),
}

# Stand-ins for the server. They get the file descriptor of the socket as argument.
NEVER_READY = "import time\ntime.sleep(30)"
CONNECTED = textwrap.dedent("""
    import os, socket, sys, time
    connection = socket.socket(fileno=int(sys.argv[1]))
    def send(number):
        data = number.to_bytes(4, "little", signed=True)
        connection.sendall(data[:1])
        time.sleep(0.05)
        connection.sendall(data[1:])
    def request():
        _, fds, _, _ = socket.recv_fds(connection, 4096, 3)
        for fd in fds:
            os.close(fd)
    send(0)
    """)
READY_AND_SILENT = CONNECTED + "time.sleep(30)"
ANSWERS_IN_PARTS = (
    CONNECTED + "request()\nsend(os.getpid())\nsend(3)\nconnection.recv(1)"
)
LOSES_THE_EXECUTION = CONNECTED + "request()\nsend(os.getpid())"


def stand_in(script: str) -> list[str]:
    return [sys.executable, "-c", script]


def compiled(directory: Path, source: str) -> str:
    (directory / "execution.py").write_text(textwrap.dedent(source) + "\n")
    py_compile.compile(
        str(directory / "execution.py"),
        cfile=str(directory / "execution.pyc"),
        doraise=True,
    )
    return "execution.pyc"


def python_fork_server():
    command = Python().fork_server()
    assert command is not None
    with closing(ForkServer(command)) as server:
        yield server


shared_fork_server = pytest.fixture(scope="module")(python_fork_server)
fork_server = pytest.fixture(python_fork_server)


@pytest.mark.parametrize("name", PROGRAMS)
def test_fork_gives_what_a_new_process_gives(
    name: str, shared_fork_server: ForkServer, tmp_path: Path
):
    program = PROGRAMS[name]
    arguments = list(program.arguments)
    (tmp_path / "helper.py").write_text("print('helper imported')\n")
    file = compiled(tmp_path, program.source)
    command = Python().execution(tmp_path, file, arguments)

    expected = run_command(tmp_path, program.timeout, command, program.stdin)
    actual = shared_fork_server.run(
        tmp_path, program.timeout, file, arguments, program.stdin
    )

    assert actual == expected


def test_server_that_does_not_start_runs_nothing(tmp_path: Path):
    with (
        closing(ForkServer(stand_in("pass"))) as server,
        pytest.raises(ForkServerError),
    ):
        server.run(tmp_path, 30, "execution.pyc", [], "")


def test_server_that_does_not_answer_holds_the_judge_until_the_time_limit(
    tmp_path: Path,
):
    start = time.monotonic()
    with closing(ForkServer(stand_in(READY_AND_SILENT))) as server:
        result = server.run(tmp_path, 0.5, "execution.pyc", [], "")

    assert result == BaseExecutionResult("", "", 0, timeout=True, memory=False)
    assert time.monotonic() - start < 0.5 + GRACE_PERIOD


def test_server_that_cannot_be_signalled_through_its_group_is_killed(
    tmp_path: Path, mocker: MockerFixture
):
    mocker.patch("os.killpg", side_effect=PermissionError)
    start = time.monotonic()
    with (
        closing(ForkServer(stand_in(NEVER_READY))) as server,
        pytest.raises(ForkServerError),
    ):
        server.run(tmp_path, 0.5, "execution.pyc", [], "")

    assert time.monotonic() - start < 0.5 + GRACE_PERIOD


def test_answers_that_arrive_in_parts_are_read(tmp_path: Path):
    with closing(ForkServer(stand_in(ANSWERS_IN_PARTS))) as server:
        result = server.run(tmp_path, 30, "execution.pyc", [], "")

    assert result == BaseExecutionResult("", "", 3, timeout=False, memory=False)


def test_server_that_its_fork_stops_is_killed_at_the_time_limit(
    fork_server: ForkServer, tmp_path: Path
):
    stops_the_server = """
        import os, signal
        print("before", flush=True)
        os.kill(os.getppid(), signal.SIGSTOP)
        """
    file = compiled(tmp_path, stops_the_server)
    start = time.monotonic()

    result = fork_server.run(tmp_path, 0.5, file, [], "")

    assert result == BaseExecutionResult("before\n", "", 0, timeout=True, memory=False)
    assert time.monotonic() - start < 0.5 + 2 * GRACE_PERIOD


def test_execution_of_which_the_exit_code_is_lost_ran_once(
    fork_server: ForkServer, tmp_path: Path
):
    kills_the_server = """
        import os, signal
        with open("ran", "a") as file:
            file.write("x")
        os.kill(os.getppid(), signal.SIGKILL)
        """
    file = compiled(tmp_path, kills_the_server)

    with pytest.raises(ExecutionLostError):
        fork_server.run(tmp_path, 30, file, [], "")

    assert (tmp_path / "ran").read_text() == "x"


def test_pipe_that_cannot_be_made_leaves_no_open_descriptors(
    tmp_path: Path, mocker: MockerFixture
):
    open_before = os.listdir("/dev/fd")
    pipe = os.pipe
    mocker.patch("os.pipe", side_effect=[pipe(), OSError(errno.EMFILE, "too many")])
    command = Python().fork_server()
    assert command is not None

    with closing(ForkServer(command)) as server, pytest.raises(ForkServerError):
        server.run(tmp_path, 30, "execution.pyc", [], "")

    assert os.listdir("/dev/fd") == open_before


def test_request_that_arrives_in_parts_is_run(
    fork_server: ForkServer, tmp_path: Path, mocker: MockerFixture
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

    result = fork_server.run(tmp_path, 30, file, ["a", "b"], "")

    assert result.stdout == "['a', 'b']\n"


def test_request_without_all_descriptors_starts_no_fork(
    fork_server: ForkServer, tmp_path: Path, mocker: MockerFixture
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
        fork_server.run(tmp_path, 30, file, [], "")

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
    fork = mocker.spy(ForkServer, "run")
    new_process = mocker.spy(execution, "run_command")

    statuses = judge_echo(tmp_path, pytestconfig, "three-contexts-stdin.yaml")

    assert statuses == ["correct"] * 3
    assert (fork.call_count, new_process.call_count) == (3, 0)


@pytest.mark.parametrize(
    ("suite", "options"),
    [
        pytest.param("two-contexts-stdin.yaml", None, id="below three units"),
        pytest.param(
            "three-contexts-stdin.yaml", {"options": {"parallel": True}}, id="parallel"
        ),
    ],
)
def test_units_run_as_new_processes_without_a_server(
    suite: str,
    options: dict | None,
    tmp_path: Path,
    pytestconfig: pytest.Config,
    mocker: MockerFixture,
):
    start = mocker.spy(ForkServer, "__init__")

    statuses = judge_echo(tmp_path, pytestconfig, suite, options)

    assert set(statuses) == {"correct"}
    assert start.call_count == 0


def test_units_run_as_new_processes_when_the_server_does_not_start(
    tmp_path: Path, pytestconfig: pytest.Config, mocker: MockerFixture
):
    mocker.patch.object(Python, "fork_server", return_value=stand_in("pass"))
    new_process = mocker.spy(execution, "run_command")

    statuses = judge_echo(tmp_path, pytestconfig, "three-contexts-stdin.yaml")

    assert statuses == ["correct"] * 3
    assert new_process.call_count == 3


def test_unit_that_the_server_lost_is_not_run_again(
    tmp_path: Path, pytestconfig: pytest.Config, mocker: MockerFixture
):
    mocker.patch.object(
        Python, "fork_server", return_value=stand_in(LOSES_THE_EXECUTION)
    )
    new_process = mocker.spy(execution, "run_command")

    statuses = judge_echo(tmp_path, pytestconfig, "three-contexts-stdin.yaml")

    assert statuses == ["internal error", "correct", "correct"]
    assert new_process.call_count == 2
