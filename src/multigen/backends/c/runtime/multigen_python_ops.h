/**
 * MultiGen Runtime Library - Python-specific Operations
 *
 * Provides Python-specific operations that complement STC containers.
 * This module focuses on Python semantics not naturally provided by STC.
 */

#ifndef MGEN_PYTHON_OPS_H
#define MGEN_PYTHON_OPS_H

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <limits.h>
#include <math.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include "multigen_error_handling.h"

#ifdef __cplusplus
extern "C" {
#endif

/**
 * Python built-in functions that aren't container-specific
 */

/**
 * Python bool() function
 */
int multigen_bool(const void* obj, int (*is_truthy)(const void*));

/**
 * Python bool() for integers
 */
int multigen_bool_int(long long value);

/**
 * Python bool() for floats
 */
int multigen_bool_float(double value);

/**
 * Python bool() for strings (C string version)
 */
int multigen_bool_cstring(const char* str);

/**
 * Python abs() function
 */
long long multigen_abs_int(long long value);
double multigen_abs_float(double value);

/**
 * Python round(x) of a float: half to even. Raises ValueError on NaN; infinity
 * or a result outside long long stops the program (mgen_overflow).
 */
long long multigen_round(double x);

/**
 * Python int(x) of a float: truncates toward zero. Raises ValueError on NaN;
 * infinity or a result outside long long stops the program (mgen_overflow).
 */
long long multigen_float_to_int(double x);

/**
 * Python ord(s): the code point of a one-character UTF-8 string.
 * Raises TypeError when s is not exactly one character, ValueError on invalid UTF-8.
 */
long long multigen_ord_str(const char* s);
/** Moves the elements of a slice to the end of an array, and returns their number. */
long long multigen_cut(void* data, long long length, size_t width, bool has_start, long long start, bool has_stop,
                       long long stop, long long step);

/* Puts `added` elements in the place of the `count` that a slice starting at `first` names, and returns how many more
 * there are. The array has room for them. */
long long multigen_splice(void* data, long long length, size_t width, long long first, long long count, long long step,
                          const void* added, long long added_count);
/* ValueError if a slice with a step takes another number of elements. */
void multigen_check_splice(long long step, long long count, long long added);
/* TypeError unless `max(*xs)` has two values or more. `type` is that of a value that is no iterable, or NULL. */
void multigen_check_several(size_t count, const char* function, const char* type);

// Python slice bounds over a sequence of `length`: the element count, with the first index in *first.
// An omitted bound passes has_* false. A zero step raises ValueError.
long long multigen_slice_adjust(long long length, bool has_start, long long start, bool has_stop, long long stop,
                                long long step, long long* first);
// chr(): a new UTF-8 string; ValueError outside range(0x110000).
char* multigen_chr(long long code);

/* A stable merge sort, as list.sort() is; with reverse, equal elements still keep their order. */
void multigen_stable_sort(void* base, size_t count, size_t size, int (*compare)(const void*, const void*),
                          bool reverse);

/* Stop the program if two neighbours of a sorted set compare equal: their order would be that of the set. */
void multigen_check_order(const void* base, size_t count, size_t size, int (*compare)(const void*, const void*));

/* Stable sort of a list by the key in the same position of a second array. */
void multigen_sort_by_key(void* base, size_t count, size_t size, const void* keys, size_t key_size,
                          int (*compare)(const void*, const void*), bool reverse);
/* A tuple key is one list per element. The list that is sorted then holds row numbers, which this compares. */
#define MULTIGEN_KEY_COLUMNS 8
typedef struct {
    const void* data;
    size_t size;
    int (*compare)(const void*, const void*);
} multigen_key_column_t;
extern multigen_key_column_t multigen_key_columns[MULTIGEN_KEY_COLUMNS];
extern size_t multigen_key_column_count;
int multigen_compare_rows(const void* a, const void* b);

/* The position of the first smallest or largest key, for min() and max() with key=. There is at least one. */
size_t multigen_best_key(const void* keys, size_t count, size_t size, int (*compare)(const void*, const void*),
                         bool largest);

/**
 * Comparators for sorting list[int], list[float] and bool keys.
 */
int multigen_qsort_cmp_bool(const void* a, const void* b);
int multigen_qsort_cmp_int(const void* a, const void* b);
int multigen_qsort_cmp_double(const void* a, const void* b);
/* Where list.insert(index, x) puts x: an index outside the list is clamped to its ends. */
static inline size_t multigen_insert_at(long long index, size_t size) {
    if (index < 0) index += (long long)size;
    return index < 0 ? 0 : index > (long long)size ? size : (size_t)index;
}

/* A zeroed class instance on the heap, with one reference, which the caller holds. */
static inline void* multigen_new_instance(size_t size, void (*destroy)(void*)) {
    mgen_instance_t** pool = mgen_pool_of(size);
    mgen_instance_t* instance = pool ? *pool : NULL;
    if (instance) {
        *pool = instance->next;
        memset(instance, 0, size);
    } else if (!(instance = (mgen_instance_t*)calloc(1, size))) {
        abort();
    }
    instance->refs = 1;
    instance->destroy = destroy;
    return instance;
}

/*
 * Python int arithmetic on 64-bit ints. A result outside long long stops the
 * program through mgen_overflow; see docs/dev/semantic-contracts.md.
 */
static inline long long multigen_add_int(long long a, long long b) {
    long long r;
    if (__builtin_expect(__builtin_add_overflow(a, b, &r), 0)) {
        mgen_overflow("int result of + needs more than 64 bits");
    }
    return r;
}

static inline long long multigen_sub_int(long long a, long long b) {
    long long r;
    if (__builtin_expect(__builtin_sub_overflow(a, b, &r), 0)) {
        mgen_overflow("int result of - needs more than 64 bits");
    }
    return r;
}

static inline long long multigen_mul_int(long long a, long long b) {
    long long r;
    if (__builtin_expect(__builtin_mul_overflow(a, b, &r), 0)) {
        mgen_overflow("int result of * needs more than 64 bits");
    }
    return r;
}

static inline long long multigen_neg_int(long long a) {
    if (a == LLONG_MIN) {
        mgen_overflow("int result of unary - needs more than 64 bits");
    }
    return -a;
}

/* Python <<: ValueError on a negative count. */
static inline long long multigen_lshift_int(long long a, long long n) {
    if (n < 0) {
        mgen_throw(MGEN_VALUE_ERROR, "negative shift count");
    }
    if (a == 0) {
        return 0;
    }
    if (n >= 64 || a > (LLONG_MAX >> n) || a < -((LLONG_MAX >> n) + 1)) {
        mgen_overflow("int result of << needs more than 64 bits");
    }
    return (long long)((unsigned long long)a << n);
}

/* Python >>: floors, so a negative a stays negative; a count of 64 or more is defined. */
static inline long long multigen_rshift_int(long long a, long long n) {
    if (n < 0) {
        mgen_throw(MGEN_VALUE_ERROR, "negative shift count");
    }
    if (n >= 64) {
        return a < 0 ? -1 : 0;
    }
    return a < 0 ? ~(~a >> n) : a >> n;
}

/* Python /: ZeroDivisionError on a zero divisor, where C gives an infinity or NaN. */
static inline double multigen_truediv_int(long long a, long long b) {
    if (b == 0) {
        mgen_raise(MGEN_ZERO_DIVISION_ERROR, "division by zero");
    }
    return (double)a / (double)b;
}

static inline double multigen_truediv_float(double a, double b) {
    if (b == 0.0) {
        mgen_throw(MGEN_ZERO_DIVISION_ERROR, "float division by zero");
    }
    return a / b;
}

/**
 * Python ** on floats: ZeroDivisionError for 0.0 to a negative power; a finite
 * result too large stops the program as Python's OverflowError would; a complex
 * result (negative base, non-integer exponent) stops it as unsupported.
 */
double multigen_pow_float(double base, double exp);

/**
 * Python // and % on ints: round toward negative infinity, not zero.
 * Raise ZeroDivisionError on b == 0; LLONG_MIN // -1 overflows.
 */
static inline long long multigen_floordiv_int(long long a, long long b) {
    if (b == 0) {
        mgen_throw(MGEN_ZERO_DIVISION_ERROR, "integer division or modulo by zero");
    }
    if (a == LLONG_MIN && b == -1) {
        mgen_overflow("int result of // needs more than 64 bits");
    }
    long long q = a / b;
    if ((a % b != 0) && ((a < 0) != (b < 0))) {
        q--;
    }
    return q;
}

/** An int stored as a float. Python keeps it an int, whose results a double gives exactly up to this size. */
static inline double multigen_whole_float(long long n, int bits) {
    if (n > (1LL << bits) || n < -(1LL << bits)) {
        mgen_unsupported("an int too large for a float is stored where a float is declared");
    }
    return (double)n;
}

/**
 * Python ** on ints. A negative exponent yields a float in Python, which this int
 * expression cannot hold, so the program stops.
 */
static inline long long multigen_pow_int(long long base, long long exp) {
    if (exp < 0) {
        mgen_unsupported("int ** negative int gives a float, which this int expression cannot hold");
    }
    long long result = 1;
    while (exp > 0) {
        if ((exp & 1) && __builtin_mul_overflow(result, base, &result)) {
            mgen_overflow("int result of ** needs more than 64 bits");
        }
        exp >>= 1;
        if (exp > 0 && __builtin_mul_overflow(base, base, &base)) {
            mgen_overflow("int result of ** needs more than 64 bits");
        }
    }
    return result;
}

static inline long long multigen_mod_int(long long a, long long b) {
    if (b == 0) {
        mgen_throw(MGEN_ZERO_DIVISION_ERROR, "integer division or modulo by zero");
    }
    if (b == -1) {
        return 0;  // LLONG_MIN % -1 is undefined in C
    }
    long long r = a % b;
    if (r != 0 && ((r < 0) != (b < 0))) {
        r += b;
    }
    return r;
}

/**
 * Python list index: count a negative index from the end; raise IndexError when out of range.
 */
static inline ptrdiff_t multigen_index_or(ptrdiff_t index, ptrdiff_t size, const char* message) {
    if (index < 0) index += size;
    if (index < 0 || index >= size) mgen_raise(MGEN_INDEX_ERROR, message);
    return index;
}

static inline ptrdiff_t multigen_index(ptrdiff_t index, ptrdiff_t size) {
    return multigen_index_or(index, size, "list index out of range");
}

static inline ptrdiff_t multigen_store_index(ptrdiff_t index, ptrdiff_t size) {
    return multigen_index_or(index, size, "list assignment index out of range");
}

/* Raise KeyError for a key a dict or set does not hold; its text is the key's repr. */
__attribute__((cold)) void multigen_missing_int(long long key);
__attribute__((cold)) void multigen_missing_float(double key);
__attribute__((cold)) void multigen_missing_str(const char* key);
__attribute__((cold)) void multigen_missing_text(const char* repr);

/* Add a value to the hash of a tuple's earlier elements. */
static inline size_t multigen_hash_mix(size_t hash, size_t value) {
    uint64_t mixed = ((uint64_t)hash ^ (uint64_t)value) * 0x9E3779B97F4A7C15u;
    return (size_t)(mixed ^ (mixed >> 32));
}
/* Raise the ValueError of unpacking `size` elements into `wanted` targets, or into more with a starred one. */
void multigen_check_unpack(long long size, long long wanted, bool starred);

/* The checks of f(**d): `taken` and `allowed` are names joined by commas; an empty `allowed` allows any. */
bool multigen_check_keyword(const char* key, const char* function, const char* taken, const char* allowed);
bool multigen_check_absent(bool given, const char* name, const char* function);
bool multigen_check_given(bool given, const char* name, const char* function);

/* Raise the TypeError of a call that spreads `size` elements over `wanted` parameters, or over more with *args. */
void multigen_check_arguments(long long size, long long wanted, bool more, const char* function);

#define multigen_missing_key(key) \
    _Generic((key), \
        double: multigen_missing_float, \
        char*: multigen_missing_str, \
        const char*: multigen_missing_str, \
        default: multigen_missing_int)(key)

/**
 * Python // and % on floats, following CPython's float_divmod.
 * Raise ZeroDivisionError on b == 0.0.
 */
static inline void multigen_divmod_float(double a, double b, double* div_out, double* mod_out) {
    if (b == 0.0) {
        mgen_throw(MGEN_ZERO_DIVISION_ERROR, "float division by zero");
    }
    double mod = fmod(a, b);
    double div = (a - mod) / b;
    if (mod != 0.0) {
        if ((b < 0) != (mod < 0)) {
            mod += b;
            div -= 1.0;
        }
    } else {
        mod = copysign(0.0, b);
    }
    double floordiv;
    if (div != 0.0) {
        floordiv = floor(div);
        if (div - floordiv > 0.5) {
            floordiv += 1.0;
        }
    } else {
        floordiv = copysign(0.0, a / b);
    }
    *div_out = floordiv;
    *mod_out = mod;
}

static inline double multigen_floordiv_float(double a, double b) {
    double div, mod;
    multigen_divmod_float(a, b, &div, &mod);
    return div;
}

static inline double multigen_mod_float(double a, double b) {
    double div, mod;
    multigen_divmod_float(a, b, &div, &mod);
    return mod;
}

/**
 * Python repr() of a float: shortest digits that round-trip, plus ".0" on whole numbers.
 * Write into buf (at least 32 bytes) and return it.
 */
char* multigen_float_repr(double x, char* buf);

/**
 * Python format(value, spec) for a spec the converter has already parsed.
 * fill/align/width: padding ('=' pads after the sign). precision: -1 if absent.
 * type: one of "dxXob" for ints, "feE%" for floats, or 0 for none.
 * Numbers are written into buf (cap bytes, sized by the converter); strings are returned in new heap memory.
 */
char* multigen_pyformat_int(long long v, char fill, char align, int width, char type, char* buf, size_t cap);
char* multigen_pyformat_float(double v, char fill, char align, int width, int precision, char type, char* buf,
                            size_t cap);
char* multigen_pyformat_str(const char* s, char fill, char align, int width, int precision);

/* A format specification with any fill, sign, prefix or grouping. All of its functions return new heap memory. */
typedef struct {
    const char* fill;    // One code point.
    char align;          // One of "<>^=".
    char sign;           // One of "-+ ".
    int prefix;          // 0x, 0o or 0b.
    char group;          // ',', '_' or 0.
    long long width;     // -1 if absent, as precision.
    long long precision;
    char type;           // As above, and "FgG" for floats.
} multigen_spec_t;
char* multigen_spec_int(long long v, multigen_spec_t f);
char* multigen_spec_float(double v, multigen_spec_t f);
char* multigen_spec_str(const char* s, multigen_spec_t f);
long long multigen_spec_size(long long size);  // A computed width or precision.

/* round(x, digits), and pow(base, exponent, modulus). */
double multigen_round_float(double x, long long digits);
long long multigen_round_int(long long x, long long digits);
long long multigen_pow_mod(long long base, long long exponent, long long modulus);

/**
 * Python min() and max() for arrays
 */
long long multigen_min_int_array(const long long* arr, size_t size);
long long multigen_max_int_array(const long long* arr, size_t size);
double multigen_min_float_array(const double* arr, size_t size);
double multigen_max_float_array(const double* arr, size_t size);

/**
 * Python sum() for arrays
 */
long long multigen_sum_int_array(const long long* arr, size_t size);
double multigen_sum_float_array(const double* arr, size_t size);

/**
 * Python range() functionality
 */
typedef struct {
    long long start;
    long long stop;
    long long step;
    long long current;
} multigen_range_t;

multigen_range_t multigen_range(long long stop);
multigen_range_t multigen_range_start_stop(long long start, long long stop);
multigen_range_t multigen_range_full(long long start, long long stop, long long step);

long long multigen_range_next(multigen_range_t* range);
int multigen_range_has_next(const multigen_range_t* range);

/**
 * Python-style string character classification
 */
int multigen_isalpha_char(char c);
int multigen_isdigit_char(char c);
int multigen_isspace_char(char c);
int multigen_isalnum_char(char c);

/**
 * Python-style string case conversion for single characters
 */
char multigen_lower_char(char c);
char multigen_upper_char(char c);

/**
 * Python ord() of one byte
 */
int multigen_ord(char c);

/**
 * Python-style comparison functions
 */
int multigen_cmp_int(long long a, long long b);
int multigen_cmp_float(double a, double b);
int multigen_cmp_string(const char* a, const char* b);

/**
 * Python-style slice object
 */
typedef struct {
    int start;
    int stop;
    int step;
    int has_start;
    int has_stop;
    int has_step;
} multigen_python_slice_t;

multigen_python_slice_t multigen_slice_new(void);
multigen_python_slice_t multigen_slice_start_stop(int start, int stop);
multigen_python_slice_t multigen_slice_full(int start, int stop, int step);

/**
 * Normalize Python slice for a given sequence length
 */
typedef struct {
    size_t start;
    size_t stop;
    size_t step;
    size_t length;
} multigen_normalized_slice_t;

multigen_error_t multigen_normalize_python_slice(const multigen_python_slice_t* slice,
                                        size_t seq_len,
                                        multigen_normalized_slice_t* result);

/**
 * Python-style exception information
 */
typedef struct {
    multigen_error_t type;
    char message[256];
    char traceback[512];
} multigen_exception_t;

extern multigen_exception_t multigen_current_exception;

void multigen_raise_exception(multigen_error_t type, const char* message);
void multigen_clear_exception(void);
int multigen_has_exception(void);
const multigen_exception_t* multigen_get_exception(void);

/**
 * Python-style assert
 */
#define multigen_assert(condition, message) \
    do { \
        if (!(condition)) { \
            multigen_raise_exception(MGEN_ERROR_RUNTIME, message); \
            return; \
        } \
    } while(0)

#define multigen_assert_return(condition, message, retval) \
    do { \
        if (!(condition)) { \
            multigen_raise_exception(MGEN_ERROR_RUNTIME, message); \
            return (retval); \
        } \
    } while(0)

/*
 * An MGEN_TRY / MGEN_EXCEPT / MGEN_END_TRY family used to live here. It shared
 * two names with the setjmp-based family in multigen_error_handling.h but had a
 * different shape: its MGEN_TRY opened no `if` block. Generated files include
 * both headers, this one last, so its definitions won and then composed with
 * the other header's MGEN_CATCH, whose leading `}` closed the `do` block and
 * left `else` with no `if`. Every generated program containing try/except
 * failed to compile, while the pipeline reported success.
 *
 * Nothing emitted MGEN_EXCEPT or MGEN_FINALLY, so the family is gone rather
 * than renamed. Exception handling lives in multigen_error_handling.h.
 */

/**
 * Python-style truthiness testing
 */
int multigen_is_truthy_int(int value);
int multigen_is_truthy_float(double value);
int multigen_is_truthy_cstring(const char* str);
int multigen_is_truthy_pointer(const void* ptr);

/**
 * Python-style type checking
 */
typedef enum {
    MGEN_TYPE_NONE,
    MGEN_TYPE_BOOL,
    MGEN_TYPE_INT,
    MGEN_TYPE_FLOAT,
    MGEN_TYPE_STRING,
    MGEN_TYPE_LIST,
    MGEN_TYPE_DICT,
    MGEN_TYPE_SET,
    MGEN_TYPE_TUPLE
} multigen_python_type_t;

const char* multigen_type_name(multigen_python_type_t type);

/**
 * Python-style format string operations (simplified)
 */
char* multigen_format_simple(const char* template_str, const char* arg);
char* multigen_format_int(const char* template_str, int value);
char* multigen_format_float(const char* template_str, double value);

/**
 * Python zip() functionality for two arrays
 */
typedef struct {
    void* first;
    void* second;
    size_t index;
    size_t size1;
    size_t size2;
    size_t element_size1;
    size_t element_size2;
} multigen_zip_iterator_t;

multigen_zip_iterator_t multigen_zip_arrays(void* arr1, size_t size1, size_t elem_size1,
                                   void* arr2, size_t size2, size_t elem_size2);

int multigen_zip_next(multigen_zip_iterator_t* iter, void** elem1, void** elem2);

/**
 * Python-style iteration helpers
 */
typedef struct {
    size_t index;
    void* element;
} multigen_enumerate_item_t;

typedef void (*multigen_python_enumerate_callback_t)(const multigen_enumerate_item_t* item, void* userdata);

void multigen_enumerate_array(void* array, size_t size, size_t element_size,
                         multigen_python_enumerate_callback_t callback, void* userdata);

/**
 * Python print() function equivalents
 */
void print_int(int value);
void print_float(double value);
void print_string(const char* str);

// Generic print macro using C11 _Generic for type-based dispatch
#define print(x) _Generic((x), \
    int: print_int, \
    long: print_int, \
    float: print_float, \
    double: print_float, \
    char*: print_string, \
    const char*: print_string, \
    default: print_int \
)(x)

#ifdef __cplusplus
}
#endif

#endif // MGEN_PYTHON_OPS_H