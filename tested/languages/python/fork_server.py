"""
A process that runs compiled Python executions as forks of itself, which saves the start
of an interpreter per execution.

The judge starts it once, as `python3 -u fork_server.py <socket>`, and sends a request per
execution over the socket: the working directory, the file and its arguments, with the
file descriptors for stdin, stdout and stderr. The answer is the pid of the fork (0 when
there is none) and, when the fork has ended, its exit code. tested.judge.forking is the
judge's side.

A fork behaves as `python3 -u <file> <arguments>` in that directory, with two exceptions:
the modules imported below are already loaded, and the stack is one frame deeper.

This file runs in the Python of the exercise and only uses the standard library. Every
module it imports is a difference with a new interpreter and makes a fork slower, so it
uses `_socket` and not `socket`, which imports twenty other modules.
"""

import _socket
import io
import marshal
import os
import sys


def _become_execution(
    cwd: str, file: str, arguments: list[str], fds: list[int]
) -> tuple:
    """In a fork: make this process what a new interpreter would be for the execution.

    :return: The code of the execution and the namespace to run it in.
    """
    for target, fd in enumerate(fds):
        os.dup2(fd, target)
        if fd > 2:
            os.close(fd)
    os.chdir(cwd)

    # New streams on the new descriptors, with the encodings and error handlers the
    # interpreter gave this process, and unbuffered output (-u).
    sys.stdin = sys.__stdin__ = io.TextIOWrapper(
        open(0, "rb", closefd=False),  # noqa: SIM115 - the stream of the execution
        encoding=sys.stdin.encoding,
        errors=sys.stdin.errors,
        write_through=True,
    )
    sys.stdout = sys.__stdout__ = io.TextIOWrapper(
        open(1, "wb", 0, closefd=False),  # noqa: SIM115 - the stream of the execution
        encoding=sys.stdout.encoding,
        errors=sys.stdout.errors,
        write_through=True,
    )
    sys.stderr = sys.__stderr__ = io.TextIOWrapper(
        open(2, "wb", 0, closefd=False),  # noqa: SIM115 - the stream of the execution
        encoding=sys.stderr.encoding,
        errors=sys.stderr.errors,
        write_through=True,
    )

    sys.argv = [file, *arguments]
    sys.path[0] = cwd
    main = type(sys)("__main__")
    main.__file__ = os.path.abspath(file)
    sys.modules["__main__"] = main

    with open(file, "rb") as compiled:
        compiled.read(16)  # the header of a .pyc file
        return marshal.load(compiled), main.__dict__


def _receive(connection: _socket.socket) -> tuple[bytes, list[int]]:
    """A request and the file descriptors sent with it."""
    message, ancillary, _, _ = connection.recvmsg(1 << 16, _socket.CMSG_LEN(3 * 4))
    fds = []
    for level, kind, data in ancillary:
        if level == _socket.SOL_SOCKET and kind == _socket.SCM_RIGHTS:
            fds += [
                int.from_bytes(data[at : at + 4], sys.byteorder)
                for at in range(0, len(data), 4)
            ]
    return message, fds


def _next_execution(connection: _socket.socket) -> tuple:
    """Answer the judge's requests. Returns in a fork only, with what it has to run."""
    while True:
        message, fds = _receive(connection)
        if not message:  # the judge is done
            sys.exit(0)
        cwd, file, *arguments = message.decode().split("\0")
        try:
            pid = os.fork()
        except OSError:
            pid = None
        if pid == 0:
            connection.close()
            return _become_execution(cwd, file, arguments, fds)
        for fd in fds:
            if fd > 2:
                os.close(fd)
        connection.sendall((pid or 0).to_bytes(4, "little", signed=True))
        if pid:
            _, status = os.waitpid(pid, 0)
            exit_code = os.waitstatus_to_exitcode(status)
            connection.sendall(exit_code.to_bytes(4, "little", signed=True))


def _report(error: BaseException):
    """End on an exception the execution did not catch, as the interpreter does."""
    # Without the frame of this file.
    error.__traceback__ = error.__traceback__ and error.__traceback__.tb_next
    sys.excepthook(type(error), error, error.__traceback__)
    if isinstance(error, KeyboardInterrupt):
        # The interpreter ends itself with the signal, after its other exit work.
        import atexit
        import signal

        signal.signal(signal.SIGINT, signal.SIG_DFL)
        atexit.register(os.kill, os.getpid(), signal.SIGINT)
    sys.exit(1)


if __name__ == "__main__":
    # The execution runs from here and not from a function, to keep the stack as shallow
    # as it can be. It ends this process like it ends an interpreter: by reaching the end,
    # by SystemExit or by another exception.
    _code, _namespace = _next_execution(_socket.socket(fileno=int(sys.argv[1])))
    try:
        exec(_code, _namespace)  # noqa: S102 - running the execution is this process's job
    except SystemExit:
        raise
    except BaseException as _error:  # noqa: BLE001 - whatever the execution raises
        _report(_error)
