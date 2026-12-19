.text

.p2align 2
.globl _anvil_main
_anvil_main:
    stp x29, x30, [sp, #-16]!
    mov x29, sp
    mov x9, #4800
    sub sp, sp, x9
Lanvil_entry_2E1:
    movz x9, #1227
    movk x9, #29179, lsl #16
    movk x9, #287, lsl #32
    str x9, [sp, #4792]
    movz x9, #65528
    movk x9, #65535, lsl #16
    movk x9, #65535, lsl #32
    movk x9, #65535, lsl #48
    str x9, [sp, #0]
    ldr x10, [sp, #0]
    mov x11, #4000
    add x11, x11, x10
    ldur x9, [x11]
    str x9, [sp, #8]
    ldr x9, [sp, #8]
    movz x10, #34464
    movk x10, #1, lsl #16
    cmp x9, x10
    b.eq Lanvil_block_2E2
    b Lanvil_block_2E3
Lanvil_block_2E2:
    ldr x0, [sp, #4792]
    mov sp, x29
    ldp x29, x30, [sp], #16
    ret
Lanvil_block_2E3:
    ldr x0, [sp, #8]
    mov sp, x29
    ldp x29, x30, [sp], #16
    ret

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
