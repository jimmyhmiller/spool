// System V x86-64 C ABI. See clj.ffi-abi for the layout of a call frame.
// rdi = entry, rsi = frame, rdx = stack argument bytes (rounded to 16).
.text
.p2align 4
.globl coil_ffi_invoke
.hidden coil_ffi_invoke
.type coil_ffi_invoke, @function
coil_ffi_invoke:
    .cfi_startproc
    push %rbp
    .cfi_def_cfa_offset 16
    .cfi_offset %rbp, -16
    mov %rsp, %rbp
    .cfi_def_cfa_register %rbp
    push %rbx
    .cfi_offset %rbx, -24
    sub $8, %rsp
    mov %rsi, %rbx
    mov %rdi, %r11
    test %rdx, %rdx
    jz 1f
    sub %rdx, %rsp
    mov 136(%rbx), %rsi
    mov %rsp, %rdi
    mov %rdx, %rcx
    shr $3, %rcx
    rep movsq
1:
    movsd 64(%rbx), %xmm0
    movsd 72(%rbx), %xmm1
    movsd 80(%rbx), %xmm2
    movsd 88(%rbx), %xmm3
    movsd 96(%rbx), %xmm4
    movsd 104(%rbx), %xmm5
    movsd 112(%rbx), %xmm6
    movsd 120(%rbx), %xmm7
    mov (%rbx), %rdi
    mov 8(%rbx), %rsi
    mov 16(%rbx), %rdx
    mov 24(%rbx), %rcx
    mov 32(%rbx), %r8
    mov 40(%rbx), %r9
    // A variadic function gets the number of vector registers.
    mov $8, %eax
    call *%r11
    mov %rax, (%rbx)
    mov %rdx, 8(%rbx)
    movsd %xmm0, 64(%rbx)
    movsd %xmm1, 72(%rbx)
    lea -8(%rbp), %rsp
    pop %rbx
    pop %rbp
    .cfi_def_cfa %rsp, 8
    ret
    .cfi_endproc
.size coil_ffi_invoke, .-coil_ffi_invoke

// Write a position-independent stub into a temporary buffer. Its literals
// travel with it into the JIT arena. Reuse a stub by updating its data
// slot, without modifying executable memory. rdi = buffer, rsi = slot.
.p2align 4
.globl coil_ffi_stub
.hidden coil_ffi_stub
.type coil_ffi_stub, @function
coil_ffi_stub:
    movups .Ltemplate(%rip), %xmm0
    movups %xmm0, (%rdi)
    mov %rsi, 16(%rdi)
    lea .Lcallback(%rip), %rax
    mov %rax, 24(%rdi)
    ret
.size coil_ffi_stub, .-coil_ffi_stub
.p2align 4
.Ltemplate:
    mov .Lslot(%rip), %r10
    jmp *.Ltarget(%rip)
    .p2align 4, 0xcc
.Lslot:   .quad 0
.Ltarget: .quad 0

// Save all argument registers before entering the managed runtime. The
// stack arguments start above the return address. A hidden result pointer
// is the first argument, and also what the function returns.
.p2align 4
.type .Lcallback, @function
.Lcallback:
    .cfi_startproc
    push %rbp
    .cfi_def_cfa_offset 16
    .cfi_offset %rbp, -16
    mov %rsp, %rbp
    .cfi_def_cfa_register %rbp
    // The last 112 bytes are for structs that arrive in two registers.
    sub $272, %rsp
    mov %rdi, (%rsp)
    mov %rsi, 8(%rsp)
    mov %rdx, 16(%rsp)
    mov %rcx, 24(%rsp)
    mov %r8, 32(%rsp)
    mov %r9, 40(%rsp)
    movsd %xmm0, 64(%rsp)
    movsd %xmm1, 72(%rsp)
    movsd %xmm2, 80(%rsp)
    movsd %xmm3, 88(%rsp)
    movsd %xmm4, 96(%rsp)
    movsd %xmm5, 104(%rsp)
    movsd %xmm6, 112(%rsp)
    movsd %xmm7, 120(%rsp)
    mov %rdi, 128(%rsp)
    lea 16(%rbp), %rax
    mov %rax, 136(%rsp)
    mov (%r10), %rdi
    mov %rsp, %rsi
    call *8(%r10)
    mov (%rsp), %rax
    mov 8(%rsp), %rdx
    movsd 64(%rsp), %xmm0
    movsd 72(%rsp), %xmm1
    leave
    .cfi_def_cfa %rsp, 8
    ret
    .cfi_endproc

// Snapshot the nonvolatile registers into the caller's stack array. The
// stack scan must include the caller's entire frame, including spills and
// saves of its own caller's registers below that array.
.p2align 4
.globl spool_stack_roots
.hidden spool_stack_roots
.type spool_stack_roots, @function
spool_stack_roots:
    mov %rbx, (%rdi)
    mov %rbp, 8(%rdi)
    mov %r12, 16(%rdi)
    mov %r13, 24(%rdi)
    mov %r14, 32(%rdi)
    mov %r15, 40(%rdi)
    mov %rsp, %rax
    ret
.size spool_stack_roots, .-spool_stack_roots

// The caller's frame record: the one of its own caller, and where it returns.
.p2align 4
.globl spool_frame_record
.hidden spool_frame_record
.type spool_frame_record, @function
spool_frame_record:
    mov %rbp, %rax
    ret
.size spool_frame_record, .-spool_frame_record

// Where the thread's own word is, in words from the thread pointer.
.p2align 4
.globl spool_thread_slot
.hidden spool_thread_slot
.type spool_thread_slot, @function
spool_thread_slot:
    mov spool_thread@GOTTPOFF(%rip), %rax
    sar $3, %rax
    ret
.size spool_thread_slot, .-spool_thread_slot
.section .tbss,"awT",@nobits
.p2align 3
.hidden spool_thread
.type spool_thread, @object
.size spool_thread, 8
.globl spool_thread
spool_thread: .zero 8
.text

// Skip whole blocks with no possible pointers into the young generation.
// rdi = first word, rsi = exclusive limit, rdx = base, rcx = byte extent.
// Return the start of the first candidate block or the unscanned tail.
// The comparisons are unsigned. A word one byte into an object can be the
// last remaining pointer to it, so do not mask alignment bits.
.p2align 4
.globl spool_skip_blocks
.hidden spool_skip_blocks
.type spool_skip_blocks, @function
spool_skip_blocks:
    mov %rdi, %rax
    lea 64(%rdi), %r8
    cmp %rsi, %r8
    ja 2f
.macro candidate at
    mov \at(%rax), %r9
    sub %rdx, %r9
    cmp %rcx, %r9
    jb 2f
.endm
.p2align 4
1:
    candidate 0
    candidate 8
    candidate 16
    candidate 24
    candidate 32
    candidate 40
    candidate 48
    candidate 56
    add $64, %rax
    lea 64(%rax), %r8
    cmp %rsi, %r8
    jbe 1b
2:
    ret
.size spool_skip_blocks, .-spool_skip_blocks
.section .note.GNU-stack,"",@progbits
