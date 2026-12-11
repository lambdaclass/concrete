#: fn concrete_body
#:   out    x0: int
#:   stack  64
	.file	"trap_component.ll"
	.text
	.globl	concrete_body                   // -- Begin function concrete_body
	.p2align	2
	.type	concrete_body,@function
concrete_body:                          // @concrete_body
	.cfi_startproc
// %bb.0:                               // %b0
	sub	sp, sp, #32
	.cfi_def_cfa_offset 32
	b	.LBB0_1
.LBB0_1:                                // %b1
	mov	w8, #50                         // =0x32
	add	w9, w8, #100
	subs	w8, w9, w9, uxtb
	cset	w8, ne
	str	w9, [sp, #28]                   // 4-byte Folded Spill
	tbz	w8, #0, .LBB0_3
	b	.LBB0_2
.LBB0_2:                                // %b2
	mov	w0, #256                        // =0x100
	add	sp, sp, #32
	ret
.LBB0_3:                                // %b3
	ldr	w10, [sp, #28]                  // 4-byte Folded Reload
	and	w8, w10, #0xff
	add	w11, w8, #106
	subs	w8, w11, w11, uxtb
	cset	w8, ne
	mov	w9, #106                        // =0x6a
	str	w11, [sp, #16]                  // 4-byte Folded Spill
	str	w10, [sp, #20]                  // 4-byte Folded Spill
	str	w9, [sp, #24]                   // 4-byte Folded Spill
	tbz	w8, #0, .LBB0_5
	b	.LBB0_4
.LBB0_4:                                // %b4
	mov	w0, #257                        // =0x101
	add	sp, sp, #32
	ret
.LBB0_5:                                // %b5
	ldr	w9, [sp, #16]                   // 4-byte Folded Reload
	ldr	w10, [sp, #20]                  // 4-byte Folded Reload
	ldr	w8, [sp, #24]                   // 4-byte Folded Reload
	and	w8, w8, #0xff
	add	w10, w8, w10, uxtb
	subs	w8, w10, w10, uxtb
	cset	w8, ne
	str	w10, [sp, #8]                   // 4-byte Folded Spill
	str	w9, [sp, #12]                   // 4-byte Folded Spill
	tbz	w8, #0, .LBB0_7
	b	.LBB0_6
.LBB0_6:                                // %b6
	mov	w0, #258                        // =0x102
	add	sp, sp, #32
	ret
.LBB0_7:                                // %b7
	ldr	w8, [sp, #8]                    // 4-byte Folded Reload
	ldr	w9, [sp, #12]                   // 4-byte Folded Reload
	and	w8, w8, #0xff
	add	w9, w8, w9, uxtb
	subs	w8, w9, w9, uxtb
	cset	w8, ne
	str	w9, [sp, #4]                    // 4-byte Folded Spill
	tbz	w8, #0, .LBB0_9
	b	.LBB0_8
.LBB0_8:                                // %b8
	mov	w0, #259                        // =0x103
	add	sp, sp, #32
	ret
.LBB0_9:                                // %b9
	ldr	w8, [sp, #4]                    // 4-byte Folded Reload
	and	w0, w8, #0xff
	add	sp, sp, #32
	ret
.Lfunc_end0:
	.size	concrete_body, .Lfunc_end0-concrete_body
	.cfi_endproc
                                        // -- End function
	.section	".note.GNU-stack","",@progbits
	.addrsig
