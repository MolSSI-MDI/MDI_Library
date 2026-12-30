import subprocess
import time

import pytest

# Maximum time (in seconds) that the codes launched by a test are allowed to run
TIMEOUT = 60
TIMEOUT_VALGRIND = 600

# Time (in seconds) that a code is given to exit after being asked to terminate
TERMINATE_TIMEOUT = 10


def get_timeout(procs):
    """Return the time limit for a set of processes, or None if there is no limit"""
    commands = [proc.args[0] for proc in procs]
    if "srun" in commands: # The codes might be waiting in the SLURM queue
        return None
    if "valgrind" in commands:
        return TIMEOUT_VALGRIND
    return TIMEOUT


def stop_process(proc):
    """Stop a process, and return whatever it wrote to any stdout and stderr pipes"""
    if proc.poll() is None:
        # Try SIGTERM first, so that mpiexec has the chance to stop its ranks
        proc.terminate()
    try:
        return proc.communicate(timeout=TERMINATE_TIMEOUT)
    except subprocess.TimeoutExpired:
        proc.kill()
    try:
        return proc.communicate(timeout=TERMINATE_TIMEOUT)
    except subprocess.TimeoutExpired as error:
        # An orphaned child process is holding the pipes open; settle for the output so far
        return error.stdout, error.stderr


def communicate_all(background=None, **procs):
    """Wait for all of the named processes to complete

    If they don't complete within the time limit, all of the processes are stopped, and the test
    fails with a message that includes their output.

    background: optional dictionary of named processes that are not waited for, but that are also
                stopped (and have their output reported) if the time limit is reached

    Returns a list of the (stdout, stderr) tuples of the processes, in the order of the arguments
    """
    timeout = get_timeout(procs.values())
    start = time.monotonic()
    outputs = {}
    try:
        for name, proc in procs.items():
            remaining = None
            if timeout is not None:
                remaining = max(0, timeout - (time.monotonic() - start))
            outputs[name] = proc.communicate(timeout=remaining)
        return [outputs[name] for name in procs]
    except subprocess.TimeoutExpired:
        pass # Handled below, so that the failure isn't reported as a chained exception

    message = "Codes did not complete within " + str(timeout) + " seconds"
    all_procs = {**(background or {}), **procs}

    # Check the status of every process before stopping any of them
    status = {name: proc.poll() for name, proc in all_procs.items()}
    for name, proc in all_procs.items():
        if name not in outputs:
            outputs[name] = stop_process(proc)
        state = "still running" if status[name] is None else "exited with code " + str(status[name])
        message += "\n\n" + name + " (" + state + "): " + str(proc.args)
        for stream, text in zip(("stdout", "stderr"), outputs[name]):
            if text is not None: # None if this stream isn't a pipe
                message += "\n--- " + name + " " + stream + " ---\n" + text.decode("utf-8", "replace")
    pytest.fail(message, pytrace=False)
