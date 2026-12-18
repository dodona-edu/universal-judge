"""
A process that runs compiled Python executions as forks of itself, which saves the start
of an interpreter per execution.

The judge starts it once, as `python3 -u fork_server.py <socket>`, and sends a request per
execution over the socket. tested.judge.forking is the judge's side and describes what
goes over the socket.

A fork behaves as `python3 -u <file> <arguments>` in that directory, with these exceptions:

- The modules imported below are already loaded.
- The stack is one frame deeper.
- All forks have the hash seed of this process.
- The parent of a fork is this process and not the judge, and it is in the process group
  of this process.
- A relative directory in PYTHONPATH is the one of this process, not of the execution.
- After a KeyboardInterrupt that the execution does not catch, a fork ends at once:
  functions registered with atexit do not run and open files are not flushed.

This file runs in the Python of the exercise and only uses the standard library. Every
module it imports is a difference with a new interpreter and makes a fork slower, so it
uses `_socket` and not `socket`, which imports twenty other modules.
"""

import _socket
import io
import os
import sys
from _frozen_importlib_external import SourcelessFileLoader


def _stream(fd: int) -> io.TextIOWrapper:
    """Standard stream 0, 1 or 2 as the interpreter makes it with -u: only stdin has a buffer."""
    name = ("stdin", "stdout", "stderr")[fd]
    current = getattr(sys, name)
    raw = io.FileIO(fd, "r" if fd == 0 else "w", closefd=False)
    raw.name = f"<{name}>"
    stream = io.TextIOWrapper(
        io.BufferedReader(raw) if fd == 0 else raw,
        encoding=current.encoding,
        errors=current.errors,
        newline="\n",
        write_through=True,
    )
    stream.mode = raw.mode[0]  # ty: ignore[invalid-assignment]
    return stream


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

    sys.stdin = sys.__stdin__ = _stream(0)
    sys.stdout = sys.__stdout__ = _stream(1)
    sys.stderr = sys.__stderr__ = _stream(2)

    sys.argv = [file, *arguments]
    sys.orig_argv[-2:] = sys.argv  # in place of this file and its socket
    sys.path[0] = cwd
    main = type(sys)("__main__")
    loader = SourcelessFileLoader("__main__", os.path.abspath(file))
    main.__dict__.update(
        __file__=loader.path, __loader__=loader, __builtins__=sys.modules["builtins"]
    )
    sys.modules["__main__"] = main
    return loader.get_code("__main__"), main.__dict__


def _next_request(connection: _socket.socket) -> tuple[list[str], list[int]]:
    """
    Wait for a request of the judge. Ends this process when the judge is done.

    :return: The working directory, the file and its arguments, or nothing for a request
             that cannot be run, and the file descriptors that came with it.
    """
    size, ancillary, flags, _ = connection.recvmsg(4, _socket.CMSG_LEN(3 * 4))
    fds = [
        int.from_bytes(data[at : at + 4], sys.byteorder)
        for level, kind, data in ancillary
        if level == _socket.SOL_SOCKET and kind == _socket.SCM_RIGHTS
        for at in range(0, len(data) - 3, 4)
    ]
    # The request can arrive in parts. The file descriptors come with the first one.
    if size:
        size += connection.recv(4 - len(size), _socket.MSG_WAITALL)
    if len(size) < 4:
        sys.exit(0)
    length = int.from_bytes(size, "little", signed=True)
    text = connection.recv(length, _socket.MSG_WAITALL)
    if len(text) < length:
        sys.exit(0)
    if len(fds) != 3 or flags & _socket.MSG_CTRUNC or text.count(b"\0") < 1:
        return [], fds
    return text.decode().split("\0"), fds


def _next_execution(connection: _socket.socket) -> tuple:
    """Answer the judge's requests. Returns in a fork only, with what it has to run."""
    connection.sendall(bytes(4))  # ready
    while True:
        request, fds = _next_request(connection)
        try:
            pid = os.fork() if request else None
        except OSError:
            pid = None
        if pid == 0:
            connection.close()
            cwd, file, *arguments = request
            return _become_execution(cwd, file, arguments, fds)
        for fd in fds:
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
    sys.last_exc = error
    sys.last_type, sys.last_value, sys.last_traceback = (
        type(error),
        error,
        error.__traceback__,
    )
    try:
        sys.excepthook(type(error), error, error.__traceback__)
    except SystemExit:
        raise
    except BaseException as hook_error:  # noqa: BLE001 - whatever the hook raises
        hook_error.__traceback__ = (
            hook_error.__traceback__ and hook_error.__traceback__.tb_next
        )
        sys.stderr.write("Error in sys.excepthook:\n")
        sys.__excepthook__(type(hook_error), hook_error, hook_error.__traceback__)
        sys.stderr.write("\nOriginal exception was:\n")
        sys.__excepthook__(type(error), error, error.__traceback__)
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
    _uncaught = None
    try:
        exec(_code, _namespace)  # noqa: S102 - running the execution is this process's job
    except SystemExit:
        raise
    except BaseException as _error:  # noqa: BLE001 - whatever the execution raises
        _uncaught = _error
    # Reported outside the handler, where the interpreter reports it too: no exception
    # is being handled when the hook runs.
    if _uncaught is not None:
        _report(_uncaught)
