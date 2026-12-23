// Apple arm64 C ABI. See clj.ffi-abi for the layout of a call frame.
// x0 = entry, x1 = frame, x2 = stack argument bytes (rounded to 16).
.text
.p2align 2
.globl _coil_ffi_invoke
.private_extern _coil_ffi_invoke
_coil_ffi_invoke:
    .cfi_startproc
    stp x29, x30, [sp, #-32]!
    .cfi_def_cfa_offset 32
    .cfi_offset x29, -32
    .cfi_offset x30, -24
    mov x29, sp
    .cfi_def_cfa_register x29
    str x19, [sp, #16]
    .cfi_offset x19, -16
    mov x19, x1
    mov x16, x0
    ldp x8, x9, [x19, #128]
    cbz x2, Lregisters
    sub sp, sp, x2
    mov x10, sp
Lcopy:
    ldp x11, x12, [x9], #16
    stp x11, x12, [x10], #16
    subs x2, x2, #16
    b.ne Lcopy
Lregisters:
    ldp x0, x1, [x19]
    ldp x2, x3, [x19, #16]
    ldp x4, x5, [x19, #32]
    ldp x6, x7, [x19, #48]
    ldp d0, d1, [x19, #64]
    ldp d2, d3, [x19, #80]
    ldp d4, d5, [x19, #96]
    ldp d6, d7, [x19, #112]
    blr x16
    stp x0, x1, [x19]
    stp d0, d1, [x19, #64]
    stp d2, d3, [x19, #80]
    mov sp, x29
    ldr x19, [sp, #16]
    ldp x29, x30, [sp], #32
    ret
    .cfi_endproc

// Write a position-independent stub into a temporary buffer. Its literals
// travel with it into the JIT arena. Reuse a stub by updating its data
// slot, without modifying executable memory. x0 = buffer, x1 = slot.
.p2align 2
.globl _coil_ffi_stub
.private_extern _coil_ffi_stub
_coil_ffi_stub:
    adr x9, Ltemplate
    ldp x10, x11, [x9]
    adr x12, Lcallback
    stp x10, x11, [x0]
    stp x1, x12, [x0, #16]
    ret
.p2align 3
Ltemplate:
    ldr x16, Lslot
    ldr x17, Ltarget
    br x17
    nop
Lslot:   .quad 0
Ltarget: .quad 0

// Save all argument registers before entering the managed runtime. The
// stack arguments start at the caller's sp. x8 is the indirect return area.
Lcallback:
    .cfi_startproc
    sub sp, sp, #160
    .cfi_def_cfa_offset 160
    stp x29, x30, [sp, #144]
    .cfi_offset x29, -16
    .cfi_offset x30, -8
    add x29, sp, #144
    stp x0, x1, [sp]
    stp x2, x3, [sp, #16]
    stp x4, x5, [sp, #32]
    stp x6, x7, [sp, #48]
    stp d0, d1, [sp, #64]
    stp d2, d3, [sp, #80]
    stp d4, d5, [sp, #96]
    stp d6, d7, [sp, #112]
    add x9, sp, #160
    stp x8, x9, [sp, #128]
    ldp x0, x16, [x16]
    mov x1, sp
    blr x16
    ldp x0, x1, [sp]
    ldp d0, d1, [sp, #64]
    ldp d2, d3, [sp, #80]
    ldp x29, x30, [sp, #144]
    add sp, sp, #160
    ret
    .cfi_endproc

// Snapshot the nonvolatile registers into the caller's 20-word stack
// array. The stack scan must include the caller's entire frame, including
// spills and saves of its own caller's registers below that array.
.p2align 2
.globl _spool_stack_roots
.private_extern _spool_stack_roots
_spool_stack_roots:
    stp x19, x20, [x0]
    stp x21, x22, [x0, #16]
    stp x23, x24, [x0, #32]
    stp x25, x26, [x0, #48]
    stp x27, x28, [x0, #64]
    stp x29, x30, [x0, #80]
    stp d8, d9, [x0, #96]
    stp d10, d11, [x0, #112]
    stp d12, d13, [x0, #128]
    stp d14, d15, [x0, #144]
    mov x0, sp
    ret

// The caller's frame record: the one of its own caller, and where it returns.
.p2align 2
.globl _spool_frame_record
.private_extern _spool_frame_record
_spool_frame_record:
    mov x0, x29
    ret

// Skip whole blocks with no possible pointers into the young generation.
// x0 = first word, x1 = exclusive limit, x2 = base, x3 = byte extent.
// Return the start of the first candidate block or the unscanned tail.
// Both comparisons are unsigned. A word one byte into an object can
// be the last remaining pointer to it, so do not mask alignment bits.
.p2align 4
.globl _spool_skip_blocks
.private_extern _spool_skip_blocks
_spool_skip_blocks:
    sub x9, x1, x0
    cmp x9, #64
    b.lo Lscan_done
    dup v4.2d, x2
    dup v5.2d, x3
Lscan_again:
    ldp q0, q1, [x0]
    ldp q2, q3, [x0, #32]
    sub v0.2d, v0.2d, v4.2d
    sub v1.2d, v1.2d, v4.2d
    sub v2.2d, v2.2d, v4.2d
    sub v3.2d, v3.2d, v4.2d
    cmhi v0.2d, v5.2d, v0.2d
    cmhi v1.2d, v5.2d, v1.2d
    cmhi v2.2d, v5.2d, v2.2d
    cmhi v3.2d, v5.2d, v3.2d
    orr v0.16b, v0.16b, v1.16b
    orr v2.16b, v2.16b, v3.16b
    orr v0.16b, v0.16b, v2.16b
    umaxv s0, v0.4s
    fmov w10, s0
    cbnz w10, Lscan_done
    add x0, x0, #64
    sub x9, x9, #64
    cmp x9, #64
    b.hs Lscan_again
Lscan_done:
    ret
