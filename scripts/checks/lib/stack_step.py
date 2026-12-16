# python3 -I stack_step.py EXE EXPECTED-STATUS: the depth one whole run of EXE moves the stack pointer
# below its value at the process's first instruction, by single-stepping every instruction (ptrace).
# Linux on aarch64 or x86-64. The `verify` shard of tests.sh compares it, on aarch64-linux hardware,
# with the bound of the published stack fact (docs/decisions.md#amendment-2026-12-06-stack-budget,
# item 3). It sees the stack pointer only: a byte addressed below it is not counted.
#
# Fail closed: the depth is printed (`measured N`, `steps N`) only for a run that stopped at its first
# instruction, was stepped to its exit without a signal, and exited with EXPECTED-STATUS. Anything else
# prints `error ...` and exits 1.
import ctypes
import os
import platform
import signal
import sys

PTRACE_TRACEME, PTRACE_SINGLESTEP = 0, 9
PTRACE_GETREGSET, NT_PRSTATUS = 0x4204, 1
LIMIT = 2_000_000
# The stack pointer's index among the 64-bit registers of NT_PRSTATUS (`user_pt_regs.sp`,
# `user_regs_struct.rsp`).
SP = {"aarch64": 31, "x86_64": 19}

libc = ctypes.CDLL(None, use_errno=True)
libc.ptrace.restype = ctypes.c_long
libc.ptrace.argtypes = [ctypes.c_long, ctypes.c_long, ctypes.c_void_p, ctypes.c_void_p]


class IOVec(ctypes.Structure):
    _fields_ = [("base", ctypes.c_void_p), ("size", ctypes.c_size_t)]


def ptrace(request, pid, address=None, data=None):
    if libc.ptrace(request, pid, address, data) < 0:
        raise OSError(ctypes.get_errno(), f"ptrace request {request:#x}")


def stack_pointer(pid, index):
    registers = (ctypes.c_uint64 * 64)()
    vector = IOVec(ctypes.addressof(registers), ctypes.sizeof(registers))
    ptrace(PTRACE_GETREGSET, pid, NT_PRSTATUS, ctypes.addressof(vector))
    if vector.size <= 8 * index:
        raise RuntimeError("the register set has no stack pointer")
    return registers[index]


def measure(exe, expected):
    index = SP[platform.machine()]
    pid = os.fork()
    if pid == 0:
        try:
            null = os.open(os.devnull, os.O_RDWR)
            for descriptor in (0, 1, 2):
                os.dup2(null, descriptor)
            ptrace(PTRACE_TRACEME, 0)
            os.execve(exe, [exe], {})
        finally:
            os._exit(127)
    done = False
    try:
        _, status = os.waitpid(pid, 0)
        if not (os.WIFSTOPPED(status) and os.WSTOPSIG(status) == signal.SIGTRAP):
            done = not os.WIFSTOPPED(status)
            raise RuntimeError(f"no stop at the first instruction: wait status {status:#x}")
        first = low = stack_pointer(pid, index)
        steps = 0
        while True:
            ptrace(PTRACE_SINGLESTEP, pid)
            _, status = os.waitpid(pid, 0)
            if os.WIFEXITED(status):
                done = True
                break
            if not (os.WIFSTOPPED(status) and os.WSTOPSIG(status) == signal.SIGTRAP):
                done = os.WIFSIGNALED(status)
                raise RuntimeError(f"stopped with wait status {status:#x} after {steps} steps")
            low = min(low, stack_pointer(pid, index))
            steps += 1
            if steps > LIMIT:
                raise RuntimeError(f"more than {LIMIT} steps")
        if os.WEXITSTATUS(status) != expected:
            raise RuntimeError(f"exit status {os.WEXITSTATUS(status)}, expected {expected}")
        if steps == 0:
            raise RuntimeError("no instruction stepped")
        return first - low, steps
    finally:
        if not done:
            os.kill(pid, signal.SIGKILL)
            os.waitpid(pid, 0)


def main():
    try:
        measured, steps = measure(sys.argv[1], int(sys.argv[2]))
    except (OSError, RuntimeError, KeyError) as e:
        print(f"error {e}")
        return 1
    print(f"measured {measured}")
    print(f"steps {steps}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
