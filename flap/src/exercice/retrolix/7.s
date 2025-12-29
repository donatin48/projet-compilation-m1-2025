.data
x:
	/* x */
	.quad 0
.text
	.globl main
.p2align 3, 144
main:
	/* Program entry point. */
	subq $8, %rsp
	call .I_154575915
	movq $0, %rdi
	call exit
.p2align 3, 144
fact:
	/* Retrolix function fact. */
	pushq %rbp
	movq %rsp, %rbp
	subq $24, %rsp
	movq %rdi, -8(%rbp)
	movq -8(%rbp), %r15
	cmpq $0, %r15
	je base
	jmp loop
base:
	movq $1, %rax
	movq %rbp, %rsp
	popq %rbp
	ret
loop:
	movq -8(%rbp), %r15
	movq %r15, -16(%rbp)
	subq $1, -16(%rbp)
	movq -16(%rbp), %rdi
	subq $8, %rsp
	call fact
	addq $8, %rsp
	movq -8(%rbp), %rax
	imulq %rax, %rax
	movq %rbp, %rsp
	popq %rbp
	ret
.p2align 3, 144
.I_154575915:
	/* Initializer for x. */
	movq $5, %rdi
	subq $8, %rsp
	call fact
	addq $8, %rsp
	movq %rax, x(%rip)
	movq x(%rip), %rdi
	subq $8, %rsp
	call observe_int
	addq $8, %rsp
	ret
