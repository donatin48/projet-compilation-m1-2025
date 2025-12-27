.data
acc:
	/* acc */
	.quad 0
.text
	.globl main
.p2align 3, 144
main:
	/* Program entry point. */
	subq $8, %rsp
	call .I_569441699
	movq $0, %rdi
	call exit
.p2align 3, 144
.I_569441699:
	/* Initializer for acc. */
	movq $5, acc(%rip)
	movq acc(%rip), %r15
	imulq $4, %r15
	movq %r15, acc(%rip)
	movq acc(%rip), %r15
	imulq $3, %r15
	movq %r15, acc(%rip)
	movq acc(%rip), %r15
	imulq $2, %r15
	movq %r15, acc(%rip)
	movq acc(%rip), %r15
	imulq $1, %r15
	movq %r15, acc(%rip)
	ret
