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
