### Slice 0 shares a register carrier across SSA and BIR

The registered stages now share the register instruction carrier and its execution
semantics. SSA promotion accounts for each residual addition and preserves origins
through synthetic operations. The reference producer checks residual-check support
and source lifetimes before promotion. Step 2 seals the SSA work-limit refusal
clause. A registered counting fixture proves that it returns the exact resource
refusal, with measurement limit + 1, if and only if its count exceeds the profile
limit. Production work-limit enforcement begins with the step-5 checker. The LCB
proof and LLVM printer premise use the final BIR.
