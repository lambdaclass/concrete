- Roadmap: the end-to-end theorem concludes adherence to declared stack, step and heap budgets
  instead of assuming it (keeping OS/loader provisioning as an explicit premise), states reactive
  progress for non-terminating servers, and adds an explicit no-recursion policy clause backed by a
  recursion/acyclicity fact; the native profile binds validated system-call instructions to modelled
  startup, exit, trap and grant events and proves the image makes no system call beyond those
  modelled calls and its declared grants and capabilities, closing for the whole image once libc is
  removed (ideas from graydon/millipede; no code taken).
