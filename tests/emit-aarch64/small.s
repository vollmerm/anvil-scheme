.text

.p2align 2
_anvil_f_2E3:
    stp x29, x30, [sp, #-16]!
    mov x29, sp
    sub sp, sp, #16
Lanvil_entry_2E4:
    str x0, [sp, #0]
    ldr x9, [sp, #0]
    and x9, x9, #7
    cmp x9, #1
    cset x9, eq
    lsl x9, x9, #4
    add x9, x9, #36
    str x9, [sp, #0]
    ldr x0, [sp, #0]
    mov sp, x29
    ldp x29, x30, [sp], #16
    ret

.p2align 2
.globl _anvil_main
_anvil_main:
    stp x29, x30, [sp, #-16]!
    mov x29, sp
    sub sp, sp, #32
Lanvil_entry_2E5:
    adrp x9, _anvil_pair_2E2@PAGE
    add x9, x9, _anvil_pair_2E2@PAGEOFF
    add x9, x9, #1
    str x9, [sp, #0]
    ldr x10, [sp, #0]
    ldur x9, [x10, #7]
    str x9, [sp, #8]
    mov x9, #8
    ldr x10, [sp, #0]
    stur x9, [x10, #15]
    ldr x9, [sp, #8]
    cmp x9, #20
    cset x9, eq
    lsl x9, x9, #4
    add x9, x9, #36
    str x9, [sp, #16]
    ldr x9, [sp, #16]
    cmp x9, #36
    b.eq Lanvil_block_2E6
    b Lanvil_block_2E7
Lanvil_block_2E6:
    ldr x0, [sp, #0]
    mov sp, x29
    ldp x29, x30, [sp], #16
    b _anvil_f_2E3
Lanvil_block_2E7:
    mov x0, #13
    mov sp, x29
    ldp x29, x30, [sp], #16
    ret

.section __DATA,__data

.p2align 3
_anvil_string_2E1:
    .quad 519
    .byte 104,105
.p2align 3

.p2align 3
_anvil_pair_2E2:
    .quad 2
    .quad _anvil_string_2E1+7
    .quad 20

.section __TEXT,__cstring
Lanvil_symbol_name_0:
    .byte 97,112,112,108,101,0

.section __DATA,__const
.p2align 3
.globl _anvil_symbol_count
_anvil_symbol_count:
    .quad 1
.globl _anvil_symbol_names
_anvil_symbol_names:
    .quad Lanvil_symbol_name_0
