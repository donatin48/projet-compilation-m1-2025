.data
.text
	.globl main
.p2align 3, 144
main:
	/* Program entry point. */
	subq $8, %rsp
	call .I_129913994
	movq $0, %rdi
	call exit
.p2align 3, 144
.I_129913994:
	/* Initializer for . */
	movq $1, %rdi
	movq $2, %rsi
	movq $3, %rdx
	movq $4, %rcx
	movq $5, %r8
	movq $6, %r9
	subq $8, %rsp
	pushq $8
	pushq $7
	call add_eight_int
	addq $24, %rsp
	movq %rax, %rdi
	subq $8, %rsp
	call observe_int
	addq $8, %rsp
	movq $0, %rdi
	subq $8, %rsp
	call exit
	addq $8, %rsp
