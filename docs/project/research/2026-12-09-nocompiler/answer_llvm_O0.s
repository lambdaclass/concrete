#: fn concrete_body
#:   out    x0: int
#:   stack  64
	.file	"answer_component.ll"
	.text
	.globl	concrete_body                   // -- Begin function concrete_body
	.p2align	2
	.type	concrete_body,@function
concrete_body:                          // @concrete_body
	.cfi_startproc
// %bb.0:                               // %b0
	b	.LBB0_1
.LBB0_1:                                // %b1
	mov	w0, #42                         // =0x2a
	ret
.Lfunc_end0:
	.size	concrete_body, .Lfunc_end0-concrete_body
	.cfi_endproc
                                        // -- End function
	.section	".note.GNU-stack","",@progbits
	.addrsig
