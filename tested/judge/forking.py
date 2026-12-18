"""
Run executions as forks of one process that the language provides (`Language.fork_server`),
in place of a new process per execution.

`ForkServer.run` gives what `run_command` gives for the same execution.

The server gets the file descriptor of a socket as last argument. What goes over that
socket, every number as 4 bytes, little-endian and signed:

- The server sends a number when it is ready.
- A request is the length of its text and the text: the working directory, the file and
  its arguments, separated by NUL. The file descriptors for stdin, stdout and stderr go
  with it.
- The server answers with the pid of the fork, or 0 when it did not fork, and with the
  exit code when the fork has ended: negative for a signal, as in `subprocess`. Only
  then does it read the next request.
"""

import contextlib
import io
import os
import selectors
import signal
import socket
import subprocess
import time
from pathlib import Path

from tested.judge.utils import BaseExecutionResult, timeout_result

# How long the server gets for what takes it no work: reporting a fork that was killed,
# and ending when it is killed itself.
GRACE_PERIOD = 1.0


class ForkServerError(Exception):
    """The server did not start the execution, which can run as a new process."""


class ExecutionLostError(Exception):
    """
    The server stopped answering after it got the execution. The execution may have run,
    in part or in full, so running it again would repeat what it did to its directory.
    """


def _encoding() -> str:
    # The one `subprocess` uses in text mode.
    return io.TextIOWrapper(io.BytesIO()).encoding


def _text(data: bytearray) -> str:
    # As `subprocess` reads output in text mode.
    return io.TextIOWrapper(io.BytesIO(data), errors="backslashreplace").read()


def _pipe(stack: contextlib.ExitStack) -> tuple[io.FileIO, io.FileIO]:
    """A pipe of which the stack closes both ends, if they are still open then."""
    read, write = os.pipe()
    return (
        stack.enter_context(open(read, "rb", buffering=0)),
        stack.enter_context(open(write, "wb", buffering=0)),
    )


class ForkServer:
    """The judge's side of a fork server. It runs one execution at a time."""

    def __init__(self, command: list[str]):
        """
        :param command: What `Language.fork_server` gives.
        """
        self._connection, theirs = socket.socketpair()
        self._ready = False
        self._received = b""
        try:
            self._process = subprocess.Popen(
                [*command, str(theirs.fileno())],
                pass_fds=[theirs.fileno()],
                stdin=subprocess.DEVNULL,
                stdout=subprocess.DEVNULL,
                # A group for the server and its forks, to stop them together.
                process_group=0,
            )
        except OSError:
            self._connection.close()
            raise
        finally:
            theirs.close()

    def close(self):
        """Stop the server and its forks. From then on it starts no executions."""
        self._connection.close()
        if self._process.returncode is not None:
            return
        # The server is not collected yet, so its pid is still its own and its group's.
        # On macOS, a group with only ended processes gives a PermissionError.
        with contextlib.suppress(ProcessLookupError, PermissionError):
            os.killpg(self._process.pid, signal.SIGKILL)
        self._process.kill()  # in case the signal to the group failed
        with contextlib.suppress(subprocess.TimeoutExpired):
            self._process.wait(GRACE_PERIOD)

    def run(
        self,
        directory: Path,
        timeout: float | None,
        file: str,
        arguments: list[str],
        stdin: str | None,
    ) -> BaseExecutionResult:
        """
        Run a file as a fork of the server.

        :raises ForkServerError: The server did not start the execution.
        :raises ExecutionLostError: The server stopped answering after it got the
                                    execution.
        """
        if self._connection.fileno() < 0:  # closed
            raise ForkServerError()
        deadline = None if timeout is None else time.monotonic() + timeout
        try:
            return self._run(directory, deadline, file, arguments, stdin)
        except BaseException:
            self.close()
            raise

    def _receive(self, deadline: float | None) -> int | None:
        """
        The next number from the server; None when the deadline passes first.

        :raises OSError: The server closed the connection.
        """
        try:
            # A part of a number that came before the deadline is kept for the next call.
            while len(self._received) < 4:
                if deadline is not None:
                    remaining = deadline - time.monotonic()
                    if remaining <= 0:
                        return None
                    self._connection.settimeout(remaining)
                part = self._connection.recv(4 - len(self._received))
                if not part:
                    raise ConnectionError("The fork server closed the connection.")
                self._received += part
        except TimeoutError:
            return None
        finally:
            self._connection.settimeout(None)
        number, self._received = self._received, b""
        return int.from_bytes(number, "little", signed=True)

    def _run(
        self,
        directory: Path,
        deadline: float | None,
        file: str,
        arguments: list[str],
        stdin: str | None,
    ) -> BaseExecutionResult:
        with contextlib.ExitStack() as pipes:
            try:
                if not self._ready:
                    if self._receive(deadline) is None:
                        raise ForkServerError()
                    self._ready = True
                stdout, stdout_of_fork = _pipe(pipes)
                stderr, stderr_of_fork = _pipe(pipes)
                # Without stdin, the fork gets the judge's own, like a new process.
                stdin_of_fork, to_stdin = (
                    (None, None) if stdin is None else _pipe(pipes)
                )
                text = "\0".join(
                    [os.path.abspath(directory), file, *arguments]
                ).encode()
                socket.send_fds(
                    self._connection,
                    [len(text).to_bytes(4, "little", signed=True) + text],
                    [
                        stdin_of_fork.fileno() if stdin_of_fork else 0,
                        stdout_of_fork.fileno(),
                        stderr_of_fork.fileno(),
                    ],
                )
            except OSError as error:
                raise ForkServerError() from error

            # The server has the execution: what goes wrong from here loses it.
            try:
                for end in (stdin_of_fork, stdout_of_fork, stderr_of_fork):
                    if end is not None:
                        end.close()
                pid = self._receive(deadline)
                if pid == 0:
                    raise ForkServerError()
                if pid is None:
                    self.close()
                    return timeout_result(None, None)

                stdout_read, stderr_read = _communicate(
                    deadline, stdin or "", to_stdin, stdout, stderr
                )
                exit_code = self._receive(deadline)
                if exit_code is None:
                    self._kill(pid)
                    return timeout_result(bytes(stdout_read), bytes(stderr_read))
                return BaseExecutionResult(
                    stdout=_text(stdout_read),
                    stderr=_text(stderr_read),
                    exit=exit_code,
                    timeout=False,
                    memory=exit_code == -9,
                )
            except OSError as error:
                raise ExecutionLostError() from error

    def _kill(self, pid: int):
        """Kill a fork at its time limit. A server that does not report it is closed."""
        with contextlib.suppress(ProcessLookupError):
            os.kill(pid, signal.SIGKILL)
        try:
            if self._receive(time.monotonic() + GRACE_PERIOD) is not None:
                return
        except OSError:
            pass  # closed, like a server that does not report in time
        self.close()


def _communicate(
    deadline: float | None,
    stdin: str,
    to_stdin: io.FileIO | None,
    stdout: io.FileIO,
    stderr: io.FileIO,
) -> tuple[bytearray, bytearray]:
    """
    Write stdin and read both outputs, until all three are closed or the deadline passes.

    :return: What was read from stdout and from stderr.
    """
    to_write = memoryview(stdin.encode(_encoding(), "backslashreplace"))
    stdout_read, stderr_read = bytearray(), bytearray()
    # Like `subprocess`: without an object in the kernel per execution.
    with selectors.PollSelector() as selector:
        selector.register(stdout, selectors.EVENT_READ, (stdout, stdout_read))
        selector.register(stderr, selectors.EVENT_READ, (stderr, stderr_read))
        if to_stdin is not None and to_write:
            os.set_blocking(to_stdin.fileno(), False)
            selector.register(to_stdin, selectors.EVENT_WRITE, (to_stdin, None))
        elif to_stdin is not None:
            to_stdin.close()

        while selector.get_map():
            wait = None if deadline is None else deadline - time.monotonic()
            if wait is not None and wait <= 0:
                break
            for key, _ in selector.select(wait):
                stream, read = key.data
                if read is not None:
                    if data := os.read(key.fd, 65536):
                        read.extend(data)
                        continue
                else:
                    try:
                        to_write = to_write[os.write(key.fd, to_write[:65536]) :]
                    except BrokenPipeError:
                        to_write = to_write[:0]
                    if to_write:
                        continue
                selector.unregister(stream)
                stream.close()
    return stdout_read, stderr_read
