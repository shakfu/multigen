/**
 * MultiGen Runtime Library - String Operations
 *
 * Provides C implementations of common Python string operations.
 * These functions handle memory management and error reporting automatically.
 */

#ifndef MGEN_STRING_OPS_H
#define MGEN_STRING_OPS_H

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <limits.h>
#include <stdbool.h>
#include "multigen_error_handling.h"

#ifdef __cplusplus
extern "C" {
#endif

// String array structure for storing multiple strings
typedef struct {
    char** strings;
    size_t count;
    size_t capacity;
} multigen_string_array_t;

/**
 * Create a new string array
 */
multigen_string_array_t* multigen_string_array_new(void);

/**
 * Free a string array and all its strings
 */
void multigen_string_array_free(multigen_string_array_t* arr);

/**
 * Add a string to the array (takes ownership of the string)
 */
multigen_error_t multigen_string_array_add(multigen_string_array_t* arr, char* str);

/**
 * Get string at index (returns NULL if out of bounds)
 */
const char* multigen_string_array_get(multigen_string_array_t* arr, size_t index);

/**
 * Get the number of strings in the array
 */
size_t multigen_string_array_size(multigen_string_array_t* arr);

/**
 * Python str.join() equivalent
 * Joins strings in array with delimiter (caller must free result)
 */
char* multigen_join(const char* delimiter, multigen_string_array_t* strings);

/**
 * Python str.upper() equivalent
 * Returns a new uppercase string (caller must free)
 */
char* multigen_str_upper(const char* str);

/**
 * Python str.lower() equivalent
 * Returns a new lowercase string (caller must free)
 */
char* multigen_str_lower(const char* str);

/**
 * Python str.strip() equivalent
 * Returns a new string with leading/trailing whitespace removed (caller must free)
 */
char* multigen_str_strip(const char* str);

/**
 * Python str.strip(chars) equivalent
 * Returns a new string with leading/trailing chars removed (caller must free)
 */
char* multigen_str_strip_chars(const char* str, const char* chars);

/**
 * Python str.find() equivalent
 * Returns index of substring or -1 if not found
 */
long long multigen_str_find(const char* str, const char* substring);

/**
 * Python str semantics over UTF-8: lengths and positions count code points.
 * find_range takes Python's start/end (negative counts from the end); replace_count takes count < 0 for all.
 */
long long multigen_str_len(const char* s);

/**
 * C ends a string at a 0 byte, so the character U+0000 is stored as the bytes C0 80, which UTF-8 never uses.
 * Output turns them into a 0 byte, and input the reverse. The flag tells that some text may hold one.
 */
#define MGEN_NUL "\300\200"
extern bool mgen_nul_seen;
int mgen_order_with_nul(const char* a, const char* b);
void multigen_text_write(FILE* f, const char* text);
int multigen_printf(FILE* f, const char* format, ...) __attribute__((format(printf, 2, 3)));

/* strcmp, which gives Python's code point order on UTF-8. */
static inline int mgen_str_order(const char* a, const char* b) {
    return __builtin_expect(mgen_nul_seen, 0) ? mgen_order_with_nul(a, b) : strcmp(a, b);
}

/**
 * What is known of the text a name or field holds, so that reading it by position does not start over each time.
 * The converter clears `text` at each store to the name or field. Nothing else changes its text.
 */
typedef struct {
    const char* text;  // The text the rest describes, or NULL.
    size_t bytes, capacity;
    long long length;        // In code points; -1 if not counted yet.
    long long at;            // A position read before, and its offset in bytes.
    size_t offset;
} mgen_text_t;

void mgen_text_measure(mgen_text_t* known, const char* s);
const char* mgen_text_seek(mgen_text_t* known, long long index);

static inline long long mgen_text_len(mgen_text_t* known, const char* s) {
    if (known->text != s || known->length < 0) mgen_text_measure(known, s);
    return known->length;
}

extern char mgen_ascii_chars[256];
/* A one-character string that is never freed. */
static inline const char* mgen_ascii_char(char c) {
    char* made = &mgen_ascii_chars[2 * (unsigned char)c];
    *made = c;
    return made;
}

/* multigen_str_index and multigen_str_slice of such a text. */
const char* mgen_text_index_wide(mgen_text_t* known, long long index);
static inline const char* mgen_text_index(mgen_text_t* known, const char* s, long long index) {
    long long size = mgen_text_len(known, s);
    if (index < 0) index += size;
    if (index < 0 || index >= size) mgen_raise(MGEN_ERROR_INDEX, "string index out of range");
    return (size_t)size == known->bytes ? mgen_ascii_char(s[index]) : mgen_text_index_wide(known, index);
}
char* mgen_text_slice(mgen_text_t* known, const char* s, long long start, long long stop);

/* `slot += more`. The text grows in place, with room to spare. */
void mgen_text_append(char* volatile* slot, mgen_text_t* known, const char* more);

/* s == literal, whose length the compiler knows. */
static inline bool mgen_str_is(const char* s, const char* literal, size_t length) {
    for (size_t i = 0; i <= length; i++) {
        if (s[i] != literal[i]) return false;
    }
    return true;
}
long long multigen_str_find_range(const char* s, const char* sub, long long start, long long end);
char* multigen_str_replace_count(const char* s, const char* old_str, const char* new_str, long long count);
char* multigen_str_lstrip(const char* s);
char* multigen_str_rstrip(const char* s);
char* multigen_str_lstrip_chars(const char* s, const char* chars);
char* multigen_str_rstrip_chars(const char* s, const char* chars);

/**
 * Python str.replace() equivalent
 * Returns a new string with all occurrences replaced (caller must free)
 */
char* multigen_str_replace(const char* str, const char* old_str, const char* new_str);

/**
 * The next field of Python's str.split(), or NULL after the last; a NULL sep splits at whitespace.
 * `*rest` starts as the text, and `*size` receives the field's length in bytes.
 */
const char* multigen_str_split_next(const char** rest, const char* sep, size_t* size);

/**
 * Safe string duplication with error handling
 */
char* multigen_strdup(const char* str);

/**
 * Convert integer to string (caller must free result)
 * Used for f-string formatting
 */
char* multigen_int_to_string(long long value);

/**
 * Python str indexing: a new one-character string; a negative index counts from the end.
 * Raises IndexError when out of range.
 */
/** Bytes in the UTF-8 code point at p, and a new string holding just that code point. */
size_t multigen_str_char_width(const char* p);
char* multigen_str_char_at(const char* p);

/** str.startswith, str.endswith and str.count (non-overlapping) with one str argument. */
bool multigen_str_startswith(const char* s, const char* prefix);
bool multigen_str_endswith(const char* s, const char* suffix);
long long multigen_str_count(const char* s, const char* sub);

/** sep.join(items): a new string. */
char* multigen_str_join(const char* sep, const char* const* items, size_t n);

const char* multigen_str_index(const char* s, long long index);

/**
 * Python str slicing s[start:stop]: a new string. Negative bounds count from
 * the end, and both bounds clamp to [0, len]; pass LLONG_MAX for an omitted stop.
 */
char* multigen_str_slice(const char* s, long long start, long long stop);

/** Python str slicing s[start:stop:step] by code point; omitted bounds pass has_* false. */
char* multigen_str_slice_step(const char* s, bool has_start, long long start, bool has_stop, long long stop,
                              long long step);

/**
 * Python int(s) in base 10: surrounding whitespace, a sign and single
 * underscores between digits are accepted. Raises ValueError on any other
 * text, and on a value outside long long, which Python would accept.
 */
long long multigen_str_to_int(const char* s);

/** Python float(s): surrounding whitespace, inf, nan and underscores between digits are accepted. */
double multigen_str_to_float(const char* s);

bool multigen_str_isalpha(const char* s);
bool multigen_str_isdecimal(const char* s);
bool multigen_str_isdigit(const char* s);
bool multigen_str_isnumeric(const char* s);
bool multigen_str_isalnum(const char* s);
bool multigen_str_isspace(const char* s);
bool multigen_str_isascii(const char* s);
bool multigen_str_isupper(const char* s);
bool multigen_str_islower(const char* s);
bool multigen_str_istitle(const char* s);

/** Each returns a new string. A fill of other than one code point raises TypeError. */
char* multigen_str_title(const char* s);
char* multigen_str_capitalize(const char* s);
char* multigen_str_swapcase(const char* s);
char* multigen_str_ljust(const char* s, long long width, const char* fill);
char* multigen_str_rjust(const char* s, long long width, const char* fill);
char* multigen_str_center(const char* s, long long width, const char* fill);
char* multigen_str_zfill(const char* s, long long width);
char* multigen_str_repeat(const char* s, long long count);
char* multigen_str_removeprefix(const char* s, const char* prefix);
char* multigen_str_removesuffix(const char* s, const char* suffix);

/** As multigen_str_find_range; index_of and rindex raise ValueError where the others return -1. */
long long multigen_str_rfind(const char* s, const char* sub, long long start, long long end);
long long multigen_str_index_of(const char* s, const char* sub, long long start, long long end);
long long multigen_str_rindex(const char* s, const char* sub, long long start, long long end);

/** Parts of a str; the caller frees `items`. A NULL sep splits at whitespace, and max < 0 sets no limit. */
typedef struct { const char* start; size_t size; } multigen_field_t;
typedef struct { multigen_field_t* items; size_t count, capacity; } multigen_fields_t;
multigen_fields_t multigen_str_split_max(const char* s, const char* sep, long long max);
multigen_fields_t multigen_str_rsplit(const char* s, const char* sep, long long max);
multigen_fields_t multigen_str_splitlines(const char* s, bool keep_ends);

/**
 * Convert float to string (caller must free result)
 * Used for f-string formatting
 */
char* multigen_float_to_string(double value);

/**
 * Convert boolean to string (returns "true" or "false")
 * Used for f-string formatting (does NOT need to be freed - returns static string)
 */
const char* multigen_bool_to_string(bool value);

/**
 * F-string sprintf helper - formats a string with variable arguments
 * Usage: multigen_sprintf_string("Hello %s, count: %s", name, int_str)
 * Returns allocated string (caller must free)
 */
char* multigen_sprintf_string(const char* format, ...);

/**
 * Concatenate two strings (returns allocated string, caller must free)
 * Used for Python's + operator with strings
 */
char* multigen_str_concat(const char* str1, const char* str2);

// A growable string for building repr() text; data is heap-allocated and NUL-terminated once written.
typedef struct {
    char* data;
    size_t len, cap;
} multigen_sb_t;

void multigen_sb_puts(multigen_sb_t* sb, const char* s);
void multigen_sb_int(multigen_sb_t* sb, long long value);
// Append Python's repr() of a str: quoted, with CPython's escapes.
void multigen_sb_str_repr(multigen_sb_t* sb, const char* s);
// Return the text, never NULL; the caller frees it.
char* multigen_sb_finish(multigen_sb_t* sb);

#ifdef __cplusplus
}
#endif

#endif // MGEN_STRING_OPS_H