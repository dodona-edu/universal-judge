"""
Run executions as forks of one process that the language provides (`Language.fork_server`),
in place of a new process per execution. For Python this saves the start of an interpreter
for every execution.

`ForkServer.run` gives what `run_command` gives for the same execution.
"""

import locale
import logging
import os
import selectors
import signal
import socket
import subprocess
import time
from pathlib import Path

from tested.judge.utils import BaseExecutionResult

_logger = logging.getLogger(__name__)


class ForkServerError(Exception):
    """The fork server did not answer. The execution has to run as a new process."""


def _text(data: bytearray) -> str:
    # As `subprocess.run(text=True, errors="backslashreplace")` reads it.
    text = data.decode(locale.getencoding(), "backslashreplace")
    return text.replace("\r\n", "\n").replace("\r", "\n")


def _kill(pid: int):
    try:
        os.kill(pid, signal.SIGKILL)
    except ProcessLookupError:
        pass


class ForkServer:
    """The judge's side of a fork server. It runs one execution at a time."""

    def __init__(self, command: list[str]):
        """
        :param command: Starts the server. The file descriptor of its socket is added
                        as last argument.
        """
        self._connection, theirs = socket.socketpair()
        self._broken = False
        try:
            self._process = subprocess.Popen(
                [*command, str(theirs.fileno())],
                pass_fds=[theirs.fileno()],
                stdin=subprocess.DEVNULL,
                stdout=subprocess.DEVNULL,
            )
        except OSError:
            self._connection.close()
            raise
        finally:
            theirs.close()

    def close(self):
        self._connection.close()
        self._process.wait()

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

        :raises ForkServerError: If the server did not answer, now or in an earlier call.
        """
        if self._broken:
            raise ForkServerError()
        try:
            return self._run(directory, timeout, file, arguments, stdin)
        except OSError, ForkServerError:
            self._broken = True
            raise ForkServerError() from None

    def _receive(self, deadline: float | None = None) -> int | None:
        """The next number from the server; None when the deadline passes first."""
        if deadline is not None:
            self._connection.settimeout(max(deadline - time.monotonic(), 0.001))
        try:
            data = self._connection.recv(4, socket.MSG_WAITALL)
        except TimeoutError:
            return None
        finally:
            self._connection.settimeout(None)
        if len(data) < 4:
            raise ForkServerError()
        return int.from_bytes(data, "little", signed=True)

    def _run(
        self,
        directory: Path,
        timeout: float | None,
        file: str,
        arguments: list[str],
        stdin: str | None,
    ) -> BaseExecutionResult:
        deadline = None if timeout is None else time.monotonic() + timeout
        stdout_read, stdout_write = os.pipe()
        stderr_read, stderr_write = os.pipe()
        if stdin is None:  # the judge's own, as a new process would inherit it
            stdin_read, stdin_write = 0, None
        else:
            stdin_read, stdin_write = os.pipe()
        ours = [fd for fd in (stdin_write, stdout_read, stderr_read) if fd is not None]
        theirs = [stdin_read, stdout_write, stderr_write]
        try:
            message = "\0".join([str(directory.resolve()), file, *arguments])
            try:
                socket.send_fds(self._connection, [message.encode()], theirs)
            finally:
                for fd in theirs:
                    if fd != 0:
                        os.close(fd)
            pid = self._receive()
            if not pid:
                raise ForkServerError()
        except BaseException:
            for fd in ours:
                os.close(fd)
            raise

        try:
            encoding = locale.getencoding()
            to_write = memoryview((stdin or "").encode(encoding, "backslashreplace"))
            output = {stdout_read: bytearray(), stderr_read: bytearray()}
            timed_out = False
            with selectors.DefaultSelector() as selector:
                for fd in output:
                    selector.register(fd, selectors.EVENT_READ)
                if stdin_write is not None and to_write:
                    os.set_blocking(stdin_write, False)
                    selector.register(stdin_write, selectors.EVENT_WRITE)
                elif stdin_write is not None:
                    os.close(stdin_write)
                    ours.remove(stdin_write)
                while any(fd in ours for fd in output):
                    wait = None if deadline is None else deadline - time.monotonic()
                    if wait is not None and wait <= 0:
                        # Like subprocess.run: keep what was read so far.
                        timed_out = True
                        break
                    for key, _ in selector.select(wait):
                        if key.fd == stdin_write:
                            try:
                                written = os.write(key.fd, to_write[:65536])
                                to_write = to_write[written:]
                            except BrokenPipeError:
                                to_write = to_write[:0]
                            if to_write:
                                continue
                        elif data := os.read(key.fd, 65536):
                            output[key.fd] += data
                            continue
                        selector.unregister(key.fd)
                        os.close(key.fd)
                        ours.remove(key.fd)

            # The output is closed, or time is up: the fork may still run.
            exit_code = None if timed_out else self._receive(deadline)
            if exit_code is None:
                _kill(pid)
                self._receive()
        except BaseException:
            _kill(pid)  # no fork is left behind when the server stops answering
            raise
        finally:
            for fd in ours:
                os.close(fd)

        if exit_code is None:
            return BaseExecutionResult(
                stdout=_text(output[stdout_read]),
                stderr=_text(output[stderr_read]),
                exit=0,
                timeout=True,
                memory=False,
            )
        return BaseExecutionResult(
            stdout=_text(output[stdout_read]),
            stderr=_text(output[stderr_read]),
            exit=exit_code,
            timeout=False,
            memory=exit_code == -9,
        )
