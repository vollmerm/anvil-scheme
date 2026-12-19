#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>

typedef int64_t anvil_value;

#define FIXNUM_SHIFT 3
#define TAG_MASK 7
#define PAIR_TAG 1
#define BOX_TAG 2
#define CLOSURE_TAG 3
#define VECTOR_TAG 4
#define SYMBOL_TAG 5
#define STRING_TAG 7

#define ANVIL_NULL 20
#define ANVIL_FALSE 36
#define ANVIL_TRUE 52
#define ANVIL_VOID 84
#define CHARACTER_LOW_BYTE 12
#define CHARACTER_MAX 0x10FFFF

#define BOX_HEADER 1
#define PAIR_HEADER 2
#define CLOSURE_HEADER 3
#define VECTOR_HEADER 4
#define STRING_HEADER 7

#define HEAP_BYTES ((size_t)8 << 30)
#define FIXNUM_LIMIT ((int64_t)1 << 60)

extern anvil_value anvil_main(void);
extern uint64_t anvil_symbol_count;
extern const char *anvil_symbol_names[];

static void write_value(FILE *out, anvil_value v);

__attribute__((noreturn)) static void panic(const char *format, ...) {
    va_list arguments;
    fflush(stdout);
    fprintf(stderr, "anvil: ");
    va_start(arguments, format);
    vfprintf(stderr, format, arguments);
    va_end(arguments);
    fprintf(stderr, "\n");
    exit(1);
}

__attribute__((noreturn)) static void wrong_type(const char *who, const char *expected, anvil_value v) {
    fflush(stdout);
    fprintf(stderr, "anvil: %s: expected %s, given ", who, expected);
    write_value(stderr, v);
    fprintf(stderr, "\n");
    exit(1);
}

__attribute__((noreturn)) void anvil_not_a_procedure(void) {
    panic("attempt to call a non-procedure");
}

__attribute__((noreturn)) void anvil_wrong_arity(void) {
    panic("procedure called with the wrong number of arguments");
}

static uint8_t *heap_next;
static uint8_t *heap_end;

static uint64_t *allocate(size_t words) {
    size_t bytes = words * sizeof(uint64_t);
    uint64_t *object;
    if (heap_next == NULL) {
        void *heap = mmap(NULL, HEAP_BYTES, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
        if (heap == MAP_FAILED) {
            panic("could not reserve the heap");
        }
        heap_next = heap;
        heap_end = heap_next + HEAP_BYTES;
    }
    if ((size_t)(heap_end - heap_next) < bytes) {
        panic("out of memory");
    }
    object = (uint64_t *)heap_next;
    heap_next += bytes;
    return object;
}

static uint64_t header(uint64_t type, uint64_t size) {
    return (size << 8) | type;
}

static uint64_t *untag(anvil_value v) {
    return (uint64_t *)((uintptr_t)v & ~(uintptr_t)TAG_MASK);
}

static anvil_value tag(uint64_t *object, int64_t t) {
    return (anvil_value)((uintptr_t)object | (uintptr_t)t);
}

static int has_tag(anvil_value v, int64_t t) {
    return (v & TAG_MASK) == t;
}

static uint64_t object_size(anvil_value v) {
    return untag(v)[0] >> 8;
}

static int is_fixnum(anvil_value v) {
    return has_tag(v, 0);
}

static anvil_value fixnum(int64_t n) {
    if (n <= -FIXNUM_LIMIT || n >= FIXNUM_LIMIT) {
        panic("integer overflow");
    }
    return (anvil_value)((uint64_t)n << FIXNUM_SHIFT);
}

static int64_t integer_value(anvil_value v) {
    return v >> FIXNUM_SHIFT;
}

static anvil_value boolean(int b) {
    return b ? ANVIL_TRUE : ANVIL_FALSE;
}

static int is_character(anvil_value v) {
    return (v & 0xff) == CHARACTER_LOW_BYTE;
}

static anvil_value character(uint32_t code) {
    return (anvil_value)(((uint64_t)code << 8) | CHARACTER_LOW_BYTE);
}

static uint32_t character_code(anvil_value v) {
    return (uint32_t)((uint64_t)v >> 8);
}

static int is_vector(anvil_value v) {
    return has_tag(v, VECTOR_TAG) && (uint64_t)v >= ((uint64_t)1 << 32);
}

static int is_closure(anvil_value v) {
    return has_tag(v, CLOSURE_TAG);
}

anvil_value anvil_cons(anvil_value a, anvil_value d) {
    uint64_t *pair = allocate(3);
    pair[0] = header(PAIR_HEADER, 0);
    pair[1] = (uint64_t)a;
    pair[2] = (uint64_t)d;
    return tag(pair, PAIR_TAG);
}

anvil_value anvil_car(anvil_value p) {
    if (!has_tag(p, PAIR_TAG)) {
        wrong_type("car", "a pair", p);
    }
    return (anvil_value)untag(p)[1];
}

anvil_value anvil_cdr(anvil_value p) {
    if (!has_tag(p, PAIR_TAG)) {
        wrong_type("cdr", "a pair", p);
    }
    return (anvil_value)untag(p)[2];
}

anvil_value anvil_box(anvil_value v) {
    uint64_t *box = allocate(2);
    box[0] = header(BOX_HEADER, 0);
    box[1] = (uint64_t)v;
    return tag(box, BOX_TAG);
}

anvil_value anvil_unbox(anvil_value b) {
    if (!has_tag(b, BOX_TAG)) {
        wrong_type("unbox", "a box", b);
    }
    return (anvil_value)untag(b)[1];
}

anvil_value anvil_set_box(anvil_value b, anvil_value v) {
    if (!has_tag(b, BOX_TAG)) {
        wrong_type("set-box!", "a box", b);
    }
    untag(b)[1] = (uint64_t)v;
    return ANVIL_VOID;
}

static anvil_value make_vector(int64_t length) {
    uint64_t *vector = allocate(1 + (size_t)length);
    vector[0] = header(VECTOR_HEADER, (uint64_t)length);
    return tag(vector, VECTOR_TAG);
}

anvil_value anvil_make_vector(anvil_value length, anvil_value fill) {
    int64_t n;
    anvil_value vector;
    if (!is_fixnum(length) || integer_value(length) < 0) {
        wrong_type("make-vector", "a non-negative integer", length);
    }
    n = integer_value(length);
    vector = make_vector(n);
    for (int64_t i = 0; i < n; i++) {
        untag(vector)[1 + i] = (uint64_t)fill;
    }
    return vector;
}

anvil_value anvil_vectorp(anvil_value v) {
    return boolean(is_vector(v));
}

anvil_value anvil_vector_length(anvil_value v) {
    if (!is_vector(v)) {
        wrong_type("vector-length", "a vector", v);
    }
    return fixnum((int64_t)object_size(v));
}

static int64_t vector_index(const char *who, anvil_value v, anvil_value index) {
    if (!is_vector(v)) {
        wrong_type(who, "a vector", v);
    }
    if (!is_fixnum(index) || integer_value(index) < 0 || (uint64_t)integer_value(index) >= object_size(v)) {
        wrong_type(who, "an index in range", index);
    }
    return integer_value(index);
}

anvil_value anvil_vector_ref(anvil_value v, anvil_value index) {
    return (anvil_value)untag(v)[1 + vector_index("vector-ref", v, index)];
}

anvil_value anvil_vector_set(anvil_value v, anvil_value index, anvil_value x) {
    untag(v)[1 + vector_index("vector-set!", v, index)] = (uint64_t)x;
    return ANVIL_VOID;
}

anvil_value anvil_alloc_bundle(int64_t count) {
    return make_vector(count);
}

anvil_value anvil_alloc_closure(void *code, int64_t count) {
    uint64_t *closure = allocate(2 + (size_t)count);
    closure[0] = header(CLOSURE_HEADER, (uint64_t)count);
    closure[1] = (uint64_t)(uintptr_t)code;
    return tag(closure, CLOSURE_TAG);
}

static void check_integers(const char *who, anvil_value a, anvil_value b) {
    if (!is_fixnum(a)) {
        wrong_type(who, "an integer", a);
    }
    if (!is_fixnum(b)) {
        wrong_type(who, "an integer", b);
    }
}

anvil_value anvil_add(anvil_value a, anvil_value b) {
    int64_t result;
    check_integers("+", a, b);
    if (__builtin_add_overflow(integer_value(a), integer_value(b), &result)) {
        panic("integer overflow");
    }
    return fixnum(result);
}

anvil_value anvil_subtract(anvil_value a, anvil_value b) {
    int64_t result;
    check_integers("-", a, b);
    if (__builtin_sub_overflow(integer_value(a), integer_value(b), &result)) {
        panic("integer overflow");
    }
    return fixnum(result);
}

anvil_value anvil_multiply(anvil_value a, anvil_value b) {
    int64_t result;
    check_integers("*", a, b);
    if (__builtin_mul_overflow(integer_value(a), integer_value(b), &result)) {
        panic("integer overflow");
    }
    return fixnum(result);
}

anvil_value anvil_numeric_equal(anvil_value a, anvil_value b) {
    check_integers("=", a, b);
    return boolean(a == b);
}

anvil_value anvil_less(anvil_value a, anvil_value b) {
    check_integers("<", a, b);
    return boolean(a < b);
}

anvil_value anvil_greater(anvil_value a, anvil_value b) {
    check_integers(">", a, b);
    return boolean(a > b);
}

anvil_value anvil_quotient(anvil_value a, anvil_value b) {
    check_integers("quotient", a, b);
    if (integer_value(b) == 0) {
        panic("quotient: division by zero");
    }
    return fixnum(integer_value(a) / integer_value(b));
}

anvil_value anvil_remainder(anvil_value a, anvil_value b) {
    check_integers("remainder", a, b);
    if (integer_value(b) == 0) {
        panic("remainder: division by zero");
    }
    return fixnum(integer_value(a) % integer_value(b));
}

anvil_value anvil_charp(anvil_value v) {
    return boolean(is_character(v));
}

anvil_value anvil_char_to_integer(anvil_value c) {
    if (!is_character(c)) {
        wrong_type("char->integer", "a character", c);
    }
    return fixnum(character_code(c));
}

anvil_value anvil_integer_to_char(anvil_value n) {
    if (!is_fixnum(n) || integer_value(n) < 0 || integer_value(n) > CHARACTER_MAX) {
        wrong_type("integer->char", "a character code", n);
    }
    return character((uint32_t)integer_value(n));
}

static anvil_value make_string(int64_t length) {
    uint64_t *string = allocate(1 + ((size_t)length + 7) / 8);
    string[0] = header(STRING_HEADER, (uint64_t)length);
    return tag(string, STRING_TAG);
}

static uint8_t *string_bytes(anvil_value s) {
    return (uint8_t *)(untag(s) + 1);
}

anvil_value anvil_stringp(anvil_value v) {
    return boolean(has_tag(v, STRING_TAG));
}

static uint8_t string_character(const char *who, anvil_value c) {
    if (!is_character(c) || character_code(c) > 255) {
        wrong_type(who, "a character below 256", c);
    }
    return (uint8_t)character_code(c);
}

anvil_value anvil_make_string(anvil_value length, anvil_value fill) {
    anvil_value s;
    uint8_t byte;
    if (!is_fixnum(length) || integer_value(length) < 0) {
        wrong_type("make-string", "a non-negative integer", length);
    }
    byte = string_character("make-string", fill);
    s = make_string(integer_value(length));
    memset(string_bytes(s), byte, (size_t)integer_value(length));
    return s;
}

anvil_value anvil_string_length(anvil_value s) {
    if (!has_tag(s, STRING_TAG)) {
        wrong_type("string-length", "a string", s);
    }
    return fixnum((int64_t)object_size(s));
}

static int64_t string_index(const char *who, anvil_value s, anvil_value index) {
    if (!has_tag(s, STRING_TAG)) {
        wrong_type(who, "a string", s);
    }
    if (!is_fixnum(index) || integer_value(index) < 0 || (uint64_t)integer_value(index) >= object_size(s)) {
        wrong_type(who, "an index in range", index);
    }
    return integer_value(index);
}

anvil_value anvil_string_ref(anvil_value s, anvil_value index) {
    return character(string_bytes(s)[string_index("string-ref", s, index)]);
}

anvil_value anvil_string_set(anvil_value s, anvil_value index, anvil_value c) {
    int64_t i = string_index("string-set!", s, index);
    string_bytes(s)[i] = string_character("string-set!", c);
    return ANVIL_VOID;
}

static const char **symbol_names;
static uint64_t symbol_count;
static uint64_t symbol_capacity;

static void load_symbols(void) {
    if (symbol_names != NULL) {
        return;
    }
    symbol_capacity = anvil_symbol_count + 16;
    symbol_names = malloc(symbol_capacity * sizeof(const char *));
    if (symbol_names == NULL) {
        panic("out of memory");
    }
    for (uint64_t i = 0; i < anvil_symbol_count; i++) {
        symbol_names[i] = anvil_symbol_names[i];
    }
    symbol_count = anvil_symbol_count;
}

static const char *symbol_name(anvil_value v) {
    load_symbols();
    return symbol_names[(uint64_t)v >> FIXNUM_SHIFT];
}

static anvil_value symbol(uint64_t index) {
    return (anvil_value)((index << FIXNUM_SHIFT) | SYMBOL_TAG);
}

anvil_value anvil_string_to_symbol(anvil_value s) {
    size_t length;
    char *name;
    if (!has_tag(s, STRING_TAG)) {
        wrong_type("string->symbol", "a string", s);
    }
    load_symbols();
    length = (size_t)object_size(s);
    for (uint64_t i = 0; i < symbol_count; i++) {
        if (strlen(symbol_names[i]) == length && memcmp(symbol_names[i], string_bytes(s), length) == 0) {
            return symbol(i);
        }
    }
    if (symbol_count == symbol_capacity) {
        symbol_capacity *= 2;
        symbol_names = realloc(symbol_names, symbol_capacity * sizeof(const char *));
        if (symbol_names == NULL) {
            panic("out of memory");
        }
    }
    name = malloc(length + 1);
    if (name == NULL) {
        panic("out of memory");
    }
    memcpy(name, string_bytes(s), length);
    name[length] = 0;
    symbol_names[symbol_count] = name;
    return symbol(symbol_count++);
}

anvil_value anvil_symbol_to_string(anvil_value v) {
    const char *name;
    size_t length;
    anvil_value s;
    if (!has_tag(v, SYMBOL_TAG)) {
        wrong_type("symbol->string", "a symbol", v);
    }
    name = symbol_name(v);
    length = strlen(name);
    s = make_string((int64_t)length);
    memcpy(string_bytes(s), name, length);
    return s;
}

static void pass_values(anvil_value *registers, anvil_value *values, int64_t count) {
    if (count <= 8) {
        for (int64_t i = 0; i < count; i++) {
            registers[i] = values[i];
        }
        return;
    }
    anvil_value bundle = make_vector(count - 7);
    for (int64_t i = 0; i < 7; i++) {
        registers[i] = values[i];
    }
    for (int64_t i = 7; i < count; i++) {
        untag(bundle)[1 + (i - 7)] = (uint64_t)values[i];
    }
    registers[7] = bundle;
}

static anvil_value *received_values(anvil_value *registers, int64_t count) {
    anvil_value *values = malloc((size_t)(count + 1) * sizeof(anvil_value));
    if (values == NULL) {
        panic("out of memory");
    }
    for (int64_t i = 0; i < count; i++) {
        values[i] = (count > 8 && i >= 7) ? (anvil_value)untag(registers[7])[1 + (i - 7)] : registers[i];
    }
    return values;
}

void anvil_collect_variadic(anvil_value *registers, anvil_value count, anvil_value closure, int64_t fixed) {
    int64_t argument_count = integer_value(count);
    int64_t capture_count = (int64_t)object_size(closure);
    anvil_value *arguments;
    anvil_value *values;
    anvil_value rest = ANVIL_NULL;
    if (argument_count < fixed) {
        anvil_wrong_arity();
    }
    arguments = received_values(registers, argument_count);
    for (int64_t i = argument_count - 1; i >= fixed; i--) {
        rest = anvil_cons(arguments[i], rest);
    }
    values = malloc((size_t)(capture_count + fixed + 1) * sizeof(anvil_value));
    if (values == NULL) {
        panic("out of memory");
    }
    for (int64_t i = 0; i < capture_count; i++) {
        values[i] = (anvil_value)untag(closure)[2 + i];
    }
    for (int64_t i = 0; i < fixed; i++) {
        values[capture_count + i] = arguments[i];
    }
    values[capture_count + fixed] = rest;
    pass_values(registers, values, capture_count + fixed + 1);
    free(arguments);
    free(values);
}

anvil_value anvil_spread(anvil_value *registers, anvil_value closure, anvil_value list) {
    int64_t count = 0;
    anvil_value *values;
    if (!is_closure(closure)) {
        anvil_not_a_procedure();
    }
    for (anvil_value cursor = list; cursor != ANVIL_NULL; cursor = (anvil_value)untag(cursor)[2]) {
        if (!has_tag(cursor, PAIR_TAG)) {
            wrong_type("apply", "a list", list);
        }
        count++;
    }
    values = malloc((size_t)(count + 1) * sizeof(anvil_value));
    if (values == NULL) {
        panic("out of memory");
    }
    count = 0;
    for (anvil_value cursor = list; cursor != ANVIL_NULL; cursor = (anvil_value)untag(cursor)[2]) {
        values[count++] = (anvil_value)untag(cursor)[1];
    }
    pass_values(registers, values, count);
    registers[8] = closure;
    free(values);
    return fixnum(count);
}

__asm__(
    ".text\n"
    ".p2align 2\n"
    ".globl _anvil_variadic_entry\n"
    "_anvil_variadic_entry:\n"
    "    stp x29, x30, [sp, #-16]!\n"
    "    mov x29, sp\n"
    "    sub sp, sp, #80\n"
    "    stp x0, x1, [sp]\n"
    "    stp x2, x3, [sp, #16]\n"
    "    stp x4, x5, [sp, #32]\n"
    "    stp x6, x7, [sp, #48]\n"
    "    str x16, [sp, #64]\n"
    "    mov x0, sp\n"
    "    mov x1, x14\n"
    "    mov x2, x15\n"
    "    mov x3, x17\n"
    "    bl _anvil_collect_variadic\n"
    "    ldr x16, [sp, #64]\n"
    "    ldp x0, x1, [sp]\n"
    "    ldp x2, x3, [sp, #16]\n"
    "    ldp x4, x5, [sp, #32]\n"
    "    ldp x6, x7, [sp, #48]\n"
    "    mov sp, x29\n"
    "    ldp x29, x30, [sp], #16\n"
    "    br x16\n"
    "\n"
    ".p2align 2\n"
    ".globl _anvil_apply\n"
    "_anvil_apply:\n"
    "    stp x29, x30, [sp, #-16]!\n"
    "    mov x29, sp\n"
    "    sub sp, sp, #80\n"
    "    mov x2, x1\n"
    "    mov x1, x0\n"
    "    mov x0, sp\n"
    "    bl _anvil_spread\n"
    "    mov x14, x0\n"
    "    ldr x15, [sp, #64]\n"
    "    ldp x0, x1, [sp]\n"
    "    ldp x2, x3, [sp, #16]\n"
    "    ldp x4, x5, [sp, #32]\n"
    "    ldp x6, x7, [sp, #48]\n"
    "    mov sp, x29\n"
    "    ldp x29, x30, [sp], #16\n"
    "    ldur x16, [x15, #5]\n"
    "    br x16\n");

static void write_utf8(FILE *out, uint32_t code) {
    if (code < 0x80) {
        fputc((int)code, out);
    } else if (code < 0x800) {
        fputc((int)(0xC0 | (code >> 6)), out);
        fputc((int)(0x80 | (code & 0x3F)), out);
    } else if (code < 0x10000) {
        fputc((int)(0xE0 | (code >> 12)), out);
        fputc((int)(0x80 | ((code >> 6) & 0x3F)), out);
        fputc((int)(0x80 | (code & 0x3F)), out);
    } else {
        fputc((int)(0xF0 | (code >> 18)), out);
        fputc((int)(0x80 | ((code >> 12) & 0x3F)), out);
        fputc((int)(0x80 | ((code >> 6) & 0x3F)), out);
        fputc((int)(0x80 | (code & 0x3F)), out);
    }
}

static void write_character(FILE *out, uint32_t code) {
    switch (code) {
    case ' ': fprintf(out, "#\\space"); break;
    case '\n': fprintf(out, "#\\newline"); break;
    case '\t': fprintf(out, "#\\tab"); break;
    case 0: fprintf(out, "#\\nul"); break;
    default:
        fprintf(out, "#\\");
        write_utf8(out, code);
    }
}

static void write_string(FILE *out, anvil_value s) {
    uint8_t *bytes = string_bytes(s);
    fputc('"', out);
    for (uint64_t i = 0; i < object_size(s); i++) {
        switch (bytes[i]) {
        case '"': fprintf(out, "\\\""); break;
        case '\\': fprintf(out, "\\\\"); break;
        case '\n': fprintf(out, "\\n"); break;
        default: fputc(bytes[i], out);
        }
    }
    fputc('"', out);
}

static const char *abbreviation(anvil_value p) {
    anvil_value head = (anvil_value)untag(p)[1];
    anvil_value tail = (anvil_value)untag(p)[2];
    const char *name;
    if (!has_tag(head, SYMBOL_TAG) || !has_tag(tail, PAIR_TAG) || (anvil_value)untag(tail)[2] != ANVIL_NULL) {
        return NULL;
    }
    name = symbol_name(head);
    if (strcmp(name, "quote") == 0) return "'";
    if (strcmp(name, "quasiquote") == 0) return "`";
    if (strcmp(name, "unquote") == 0) return ",";
    if (strcmp(name, "unquote-splicing") == 0) return ",@";
    return NULL;
}

static void write_value(FILE *out, anvil_value v) {
    if (is_fixnum(v)) {
        fprintf(out, "%lld", (long long)integer_value(v));
    } else if (v == ANVIL_NULL) {
        fprintf(out, "()");
    } else if (v == ANVIL_FALSE) {
        fprintf(out, "#f");
    } else if (v == ANVIL_TRUE) {
        fprintf(out, "#t");
    } else if (v == ANVIL_VOID) {
        fprintf(out, "#<void>");
    } else if (is_character(v)) {
        write_character(out, character_code(v));
    } else if (has_tag(v, SYMBOL_TAG)) {
        fprintf(out, "%s", symbol_name(v));
    } else if (has_tag(v, STRING_TAG)) {
        write_string(out, v);
    } else if (has_tag(v, BOX_TAG)) {
        fprintf(out, "#&");
        write_value(out, (anvil_value)untag(v)[1]);
    } else if (is_closure(v)) {
        fprintf(out, "#<procedure>");
    } else if (is_vector(v)) {
        fprintf(out, "#(");
        for (uint64_t i = 0; i < object_size(v); i++) {
            if (i > 0) fputc(' ', out);
            write_value(out, (anvil_value)untag(v)[1 + i]);
        }
        fputc(')', out);
    } else if (has_tag(v, PAIR_TAG)) {
        const char *prefix = abbreviation(v);
        if (prefix != NULL) {
            fprintf(out, "%s", prefix);
            write_value(out, (anvil_value)untag((anvil_value)untag(v)[2])[1]);
            return;
        }
        fputc('(', out);
        write_value(out, (anvil_value)untag(v)[1]);
        for (anvil_value rest = (anvil_value)untag(v)[2]; rest != ANVIL_NULL; rest = (anvil_value)untag(rest)[2]) {
            if (!has_tag(rest, PAIR_TAG)) {
                fprintf(out, " . ");
                write_value(out, rest);
                break;
            }
            fputc(' ', out);
            write_value(out, (anvil_value)untag(rest)[1]);
        }
        fputc(')', out);
    } else {
        fprintf(out, "#<unknown %llx>", (unsigned long long)v);
    }
}

int main(void) {
    write_value(stdout, anvil_main());
    fputc('\n', stdout);
    return 0;
}
