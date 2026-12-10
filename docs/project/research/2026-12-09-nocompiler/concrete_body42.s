# Concrete slice-0 answer.con, LCB AArch64 compatibility backend output (unmodified instructions), typed for NoCompiler.
#: fn concrete_body
#:   out    x0: int(42)
#:   stack  32
.text
.text
.globl concrete_body
.type concrete_body, %function
.p2align 2
concrete_body:
	sub sp, sp, #32
.L_lcb_block_13_concrete_body_b0:
	b .L_lcb_block_13_concrete_body_b1
.L_lcb_block_13_concrete_body_b1:
	movz w9, #20
	movz w10, #22
	add w9, w9, w10
	str w9, [sp, #0]
	ldr w9, [sp, #0]
	movz w10, #0
	sub w9, w9, w10
	str w9, [sp, #8]
	ldr w9, [sp, #8]
	movz w10, #255
	and w9, w9, w10
	str w9, [sp, #16]
	ldr w9, [sp, #16]
	movz w10, #0
	add w9, w9, w10
	str w9, [sp, #24]
	ldr w0, [sp, #24]
	add sp, sp, #32
	ret
.size concrete_body, .-concrete_body
