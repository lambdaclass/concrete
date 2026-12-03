### Slice 0 shares a register carrier across SSA and BIR

The registered stages now share the register instruction carrier and its execution
semantics. SSA promotion accounts for each residual addition and preserves origins
through synthetic operations. The reference producer checks residual-check support
and source lifetimes before promotion, and reports a resource refusal at the first
step beyond its profile budget. The LCB proof and LLVM printer premise use the final BIR.
