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
	movq $1, -16(%rbp)
	movq -8(%rbp), %r15
	movq %r15, -24(%rbp)
loop:
	movq -24(%rbp), %r15
	cmpq $0, %r15
	je done
	jmp body
body:
	movq -16(%rbp), %r15
	imulq -24(%rbp), %r15
	movq %r15, -16(%rbp)
	movq -24(%rbp), %r15
	movq %r15, -24(%rbp)
	subq $1, -24(%rbp)
	jmp loop
done:
	movq -16(%rbp), %rax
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
