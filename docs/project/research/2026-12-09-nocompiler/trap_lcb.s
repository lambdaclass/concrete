#: fn concrete_body
#:   out    x0: int
#:   stack  336
.text
.text
.globl concrete_body
.type concrete_body, %function
.p2align 2
concrete_body:
	sub sp, sp, #336
.L_lcb_block_13_concrete_body_b0:
	b .L_lcb_block_13_concrete_body_b1
.L_lcb_block_13_concrete_body_b1:
	movz w9, #100
	movz w10, #50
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
	ldr w9, [sp, #8]
	movz w10, #256
	cmp w9, w10
	cset w9, lo
	str w9, [sp, #32]
	ldr w9, [sp, #32]
	movz w10, #0
	cmp w9, w10
	cset w9, eq
	str w9, [sp, #40]
	ldr w9, [sp, #40]
	cbz w9, .L_lcb_edge_13_concrete_body_b1
	b .L_lcb_block_13_concrete_body_b2
.L_lcb_edge_13_concrete_body_b1:
	ldr w9, [sp, #24]
	str w9, [sp, #296]
	ldr w9, [sp, #296]
	str w9, [sp, #48]
	b .L_lcb_block_13_concrete_body_b3
.L_lcb_block_13_concrete_body_b2:
	movz w0, #256
	add sp, sp, #336
	ret
.L_lcb_block_13_concrete_body_b3:
	ldr w9, [sp, #48]
	movz w10, #106
	add w9, w9, w10
	str w9, [sp, #56]
	ldr w9, [sp, #56]
	movz w10, #0
	sub w9, w9, w10
	str w9, [sp, #64]
	ldr w9, [sp, #64]
	movz w10, #255
	and w9, w9, w10
	str w9, [sp, #72]
	ldr w9, [sp, #72]
	movz w10, #0
	add w9, w9, w10
	str w9, [sp, #80]
	ldr w9, [sp, #64]
	movz w10, #256
	cmp w9, w10
	cset w9, lo
	str w9, [sp, #88]
	ldr w9, [sp, #88]
	movz w10, #0
	cmp w9, w10
	cset w9, eq
	str w9, [sp, #96]
	ldr w9, [sp, #96]
	cbz w9, .L_lcb_edge_13_concrete_body_b3
	b .L_lcb_block_13_concrete_body_b4
.L_lcb_edge_13_concrete_body_b3:
	ldr w9, [sp, #80]
	str w9, [sp, #296]
	ldr w9, [sp, #48]
	str w9, [sp, #304]
	movz w9, #106
	str w9, [sp, #312]
	ldr w9, [sp, #296]
	str w9, [sp, #104]
	ldr w9, [sp, #304]
	str w9, [sp, #112]
	ldr w9, [sp, #312]
	str w9, [sp, #120]
	b .L_lcb_block_13_concrete_body_b5
.L_lcb_block_13_concrete_body_b4:
	movz w0, #257
	add sp, sp, #336
	ret
.L_lcb_block_13_concrete_body_b5:
	ldr w9, [sp, #112]
	ldr w10, [sp, #120]
	add w9, w9, w10
	str w9, [sp, #128]
	ldr w9, [sp, #128]
	movz w10, #0
	sub w9, w9, w10
	str w9, [sp, #136]
	ldr w9, [sp, #136]
	movz w10, #255
	and w9, w9, w10
	str w9, [sp, #144]
	ldr w9, [sp, #144]
	movz w10, #0
	add w9, w9, w10
	str w9, [sp, #152]
	ldr w9, [sp, #136]
	movz w10, #256
	cmp w9, w10
	cset w9, lo
	str w9, [sp, #160]
	ldr w9, [sp, #160]
	movz w10, #0
	cmp w9, w10
	cset w9, eq
	str w9, [sp, #168]
	ldr w9, [sp, #168]
	cbz w9, .L_lcb_edge_13_concrete_body_b5
	b .L_lcb_block_13_concrete_body_b6
.L_lcb_edge_13_concrete_body_b5:
	ldr w9, [sp, #152]
	str w9, [sp, #296]
	ldr w9, [sp, #112]
	str w9, [sp, #304]
	ldr w9, [sp, #120]
	str w9, [sp, #312]
	ldr w9, [sp, #104]
	str w9, [sp, #320]
	ldr w9, [sp, #296]
	str w9, [sp, #176]
	ldr w9, [sp, #304]
	str w9, [sp, #184]
	ldr w9, [sp, #312]
	str w9, [sp, #192]
	ldr w9, [sp, #320]
	str w9, [sp, #200]
	b .L_lcb_block_13_concrete_body_b7
.L_lcb_block_13_concrete_body_b6:
	movz w0, #258
	add sp, sp, #336
	ret
.L_lcb_block_13_concrete_body_b7:
	ldr w9, [sp, #200]
	ldr w10, [sp, #176]
	add w9, w9, w10
	str w9, [sp, #208]
	ldr w9, [sp, #208]
	movz w10, #0
	sub w9, w9, w10
	str w9, [sp, #216]
	ldr w9, [sp, #216]
	movz w10, #255
	and w9, w9, w10
	str w9, [sp, #224]
	ldr w9, [sp, #224]
	movz w10, #0
	add w9, w9, w10
	str w9, [sp, #232]
	ldr w9, [sp, #216]
	movz w10, #256
	cmp w9, w10
	cset w9, lo
	str w9, [sp, #240]
	ldr w9, [sp, #240]
	movz w10, #0
	cmp w9, w10
	cset w9, eq
	str w9, [sp, #248]
	ldr w9, [sp, #248]
	cbz w9, .L_lcb_edge_13_concrete_body_b7
	b .L_lcb_block_13_concrete_body_b8
.L_lcb_edge_13_concrete_body_b7:
	ldr w9, [sp, #232]
	str w9, [sp, #296]
	ldr w9, [sp, #184]
	str w9, [sp, #304]
	ldr w9, [sp, #192]
	str w9, [sp, #312]
	ldr w9, [sp, #200]
	str w9, [sp, #320]
	ldr w9, [sp, #176]
	str w9, [sp, #328]
	ldr w9, [sp, #296]
	str w9, [sp, #256]
	ldr w9, [sp, #304]
	str w9, [sp, #264]
	ldr w9, [sp, #312]
	str w9, [sp, #272]
	ldr w9, [sp, #320]
	str w9, [sp, #280]
	ldr w9, [sp, #328]
	str w9, [sp, #288]
	b .L_lcb_block_13_concrete_body_b9
.L_lcb_block_13_concrete_body_b8:
	movz w0, #259
	add sp, sp, #336
	ret
.L_lcb_block_13_concrete_body_b9:
	ldr w0, [sp, #256]
	add sp, sp, #336
	ret
.size concrete_body, .-concrete_body
