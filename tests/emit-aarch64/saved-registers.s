.text

.p2align 2
.globl _anvil_main
_anvil_main:
    stp x29, x30, [sp, #-16]!
    mov x29, sp
    sub sp, sp, #32
    stp x19, x20, [sp, #0]
    str x21, [sp, #16]
Lanvil_entry_2E1:
    mov x19, #8
    str x19, [sp, #24]
    ldur x20, [x19, #7]
    ldr x10, [sp, #24]
    cmp x20, x10
    cset x21, eq
    lsl x21, x21, #4
    add x21, x21, #36
    cmp x21, #36
    b.eq Lanvil_block_2E2
    b Lanvil_block_2E3
Lanvil_block_2E2:
    mov x0, x20
    ldp x19, x20, [sp, #0]
    ldr x21, [sp, #16]
    mov sp, x29
    ldp x29, x30, [sp], #16
    ret
Lanvil_block_2E3:
    mov x0, x19
    ldp x19, x20, [sp, #0]
    ldr x21, [sp, #16]
    mov sp, x29
    ldp x29, x30, [sp], #16
    b _anvil_apply

.section __DATA,__data

.section __TEXT,__cstring

.section __DATA,__const
.p2align 3
.globl _anvil_symbol_count
_anvil_symbol_count:
    .quad 0
.globl _anvil_symbol_names
_anvil_symbol_names:
    .quad 0
