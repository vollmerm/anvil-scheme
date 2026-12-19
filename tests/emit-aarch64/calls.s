.text

.p2align 2
_anvil_g_2E1_2Fentry:
    stp x29, x30, [sp, #-16]!
    mov x29, sp
    sub sp, sp, #16
Lanvil_entry_2E2:
    cmp x14, #8
    b.eq 1f
    b _anvil_wrong_arity
1:
    str x15, [sp, #0]
    ldr x10, [sp, #0]
    ldur x1, [x10, #13]
    mov sp, x29
    ldp x29, x30, [sp], #16
    b _anvil_g_2E1

.p2align 2
.globl _anvil_main
_anvil_main:
    stp x29, x30, [sp, #-16]!
    mov x29, sp
    sub sp, sp, #16
Lanvil_entry_2E3:
    adrp x0, _anvil_g_2E1_2Fentry@PAGE
    add x0, x0, _anvil_g_2E1_2Fentry@PAGEOFF
    mov x1, #1
    bl _anvil_alloc_closure
    str x0, [sp, #0]
    ldr x15, [sp, #0]
    mov x14, #8
    and x16, x15, #7
    cmp x16, #3
    b.eq 1f
    b _anvil_not_a_procedure
1:
    ldur x16, [x15, #5]
    blr x16
    ldr x15, [sp, #0]
    and x16, x15, #7
    cmp x16, #3
    b.eq 1f
    b _anvil_not_a_procedure
1:
    ldur x16, [x15, #5]
    mov sp, x29
    ldp x29, x30, [sp], #16
    br x16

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
