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
add_eight_int_:
	/* Retrolix function add_eight_int_. */
	pushq %rbp
	movq %rsp, %rbp
	subq $56, %rsp
	movq 16(%rbp), %r15
	movq %r15, -8(%rbp)
	movq 24(%rbp), %r15
	addq %r15, -8(%rbp)
	movq 32(%rbp), %r15
	movq %r15, -16(%rbp)
	movq 40(%rbp), %r15
	addq %r15, -16(%rbp)
	movq 48(%rbp), %r15
	movq %r15, -24(%rbp)
	movq 56(%rbp), %r15
	addq %r15, -24(%rbp)
	movq 64(%rbp), %r15
	movq %r15, -32(%rbp)
	movq 72(%rbp), %r15
	addq %r15, -32(%rbp)
	movq -8(%rbp), %r15
	movq %r15, -40(%rbp)
	movq -16(%rbp), %r15
	addq %r15, -40(%rbp)
	movq -24(%rbp), %r15
	movq %r15, -48(%rbp)
	movq -32(%rbp), %r15
	addq %r15, -48(%rbp)
	movq -40(%rbp), %rax
	addq -48(%rbp), %rax
	movq %rbp, %rsp
	popq %rbp
	ret
.p2align 3, 144
.I_129913994:
	/* Initializer for . */
	subq $8, %rsp
	pushq $8
	pushq $7
	pushq $6
	pushq $5
	pushq $4
	pushq $3
	pushq $2
	pushq $1
	call add_eight_int_
	addq $72, %rsp
	movq %rax, %rdi
	subq $8, %rsp
	call observe_int
	addq $8, %rsp
	ret
