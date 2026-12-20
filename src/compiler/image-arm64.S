// Each cold entry is two instructions. adr x16, . identifies the entry.
// The second instruction branches to the adapter until the native body
// is ready. Only that aligned B instruction is ever replaced, by another
// B. Either destination is valid for the lifetime of the program.
.text
.p2align 2
.globl _coil_image_adapter
.private_extern _coil_image_adapter
_coil_image_adapter:
    adr x9, Ltemplate
    ldp x10, x11, [x9]
    adr x12, Lresolve
    stp x10, x11, [x0]
    stp x1, x12, [x0, #16]
    ret
.p2align 3
Ltemplate:
    ldr x15, Limage
    ldr x17, Ltarget
    br x17
    nop
Limage:  .quad 0
Ltarget: .quad 0

// x0-x4 hold all the arguments in both Clojure entry conventions. This
// adapter disappears from the stack before entering the actual function.
Lresolve:
    .cfi_startproc
    sub sp, sp, #64
    .cfi_def_cfa_offset 64
    stp x29, x30, [sp, #48]
    .cfi_offset x29, -16
    .cfi_offset x30, -8
    add x29, sp, #48
    stp x0, x1, [sp]
    stp x2, x3, [sp, #16]
    str x4, [sp, #32]
    mov x0, x15
    mov x1, x16
    ldr x17, [x15]
    blr x17
    mov x16, x0
    ldp x0, x1, [sp]
    ldp x2, x3, [sp, #16]
    ldr x4, [sp, #32]
    ldp x29, x30, [sp, #48]
    add sp, sp, #64
    br x16
    .cfi_endproc
