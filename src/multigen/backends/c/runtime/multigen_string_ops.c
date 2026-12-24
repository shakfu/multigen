/**
 * MultiGen Runtime Library - String Operations Implementation
 */

#define _POSIX_C_SOURCE 200809L

#include "multigen_string_ops.h"
#include "multigen_python_ops.h"
#include <stdarg.h>
#include <stdbool.h>
#include "multigen_unicode_case.h"

// String array implementation
multigen_string_array_t* multigen_string_array_new(void) {
    multigen_string_array_t* arr = malloc(sizeof(multigen_string_array_t));
    if (!arr) {
        MGEN_SET_ERROR(MGEN_ERROR_MEMORY, "Failed to allocate string array");
        return NULL;
    }

    arr->strings = NULL;
    arr->count = 0;
    arr->capacity = 0;
    return arr;
}

void multigen_string_array_free(multigen_string_array_t* arr) {
    if (!arr) return;

    for (size_t i = 0; i < arr->count; i++) {
        free(arr->strings[i]);
    }
    free(arr->strings);
    free(arr);
}

multigen_error_t multigen_string_array_add(multigen_string_array_t* arr, char* str) {
    if (!arr) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "String array is NULL");
        return MGEN_ERROR_VALUE;
    }

    if (arr->count >= arr->capacity) {
        size_t new_capacity = arr->capacity == 0 ? 8 : arr->capacity * 2;
        char** new_strings = realloc(arr->strings, new_capacity * sizeof(char*));
        if (!new_strings) {
            MGEN_SET_ERROR(MGEN_ERROR_MEMORY, "Failed to resize string array");
            return MGEN_ERROR_MEMORY;
        }
        arr->strings = new_strings;
        arr->capacity = new_capacity;
    }

    arr->strings[arr->count++] = str;
    return MGEN_OK;
}

const char* multigen_string_array_get(multigen_string_array_t* arr, size_t index) {
    if (!arr || index >= arr->count) {
        return NULL;
    }
    return arr->strings[index];
}

size_t multigen_string_array_size(multigen_string_array_t* arr) {
    return arr ? arr->count : 0;
}

char* multigen_join(const char* delimiter, multigen_string_array_t* strings) {
    if (!strings || strings->count == 0) {
        return multigen_strdup("");
    }

    if (!delimiter) delimiter = "";

    // Calculate total length needed
    size_t total_len = 0;
    size_t delim_len = strlen(delimiter);

    for (size_t i = 0; i < strings->count; i++) {
        if (strings->strings[i]) {
            total_len += strlen(strings->strings[i]);
        }
        if (i < strings->count - 1) {
            total_len += delim_len;
        }
    }

    char* result = malloc(total_len + 1);
    if (!result) {
        MGEN_SET_ERROR(MGEN_ERROR_MEMORY, "Failed to allocate memory for joined string");
        return NULL;
    }

    result[0] = '\0';
    for (size_t i = 0; i < strings->count; i++) {
        if (strings->strings[i]) {
            strcat(result, strings->strings[i]);
        }
        if (i < strings->count - 1) {
            strcat(result, delimiter);
        }
    }

    return result;
}

char* multigen_strdup(const char* str) {
    if (!str) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "String is NULL");
        return NULL;
    }

    size_t len = strlen(str);
    char* result = malloc(len + 1);
    if (!result) {
        MGEN_SET_ERROR(MGEN_ERROR_MEMORY, "Failed to allocate memory for string");
        return NULL;
    }

    strcpy(result, str);
    return result;
}



// ---- Python str semantics over UTF-8: positions and lengths count code points. ----

// Decode one code point at p into *cp; return its byte length. An invalid byte counts as one code point.
static size_t utf8_decode(const char* p, unsigned* cp) {
    const unsigned char* u = (const unsigned char*)p;
    size_t n = u[0] < 0x80 ? 1 : (u[0] >> 5) == 0x6 ? 2 : (u[0] >> 4) == 0xE ? 3 : (u[0] >> 3) == 0x1E ? 4 : 0;
    if (n == 0) {
        *cp = u[0];
        return 1;
    }
    unsigned c = n == 1 ? u[0] : u[0] & (0x7Fu >> n);
    for (size_t i = 1; i < n; i++) {
        if ((u[i] & 0xC0) != 0x80) {
            *cp = u[0];
            return 1;
        }
        c = (c << 6) | (u[i] & 0x3F);
    }
    *cp = c;
    return n;
}

// Python's str.isspace() set.
static bool py_isspace(unsigned c) {
    return (c >= 0x09 && c <= 0x0D) || (c >= 0x1C && c <= 0x20) || c == 0x85 || c == 0xA0 || c == 0x1680 ||
           (c >= 0x2000 && c <= 0x200A) || c == 0x2028 || c == 0x2029 || c == 0x202F || c == 0x205F || c == 0x3000;
}


static int compare_case_map(const void* key, const void* entry) {
    uint32_t c = *(const uint32_t*)key, from = ((const multigen_case_map_t*)entry)->from;
    return c < from ? -1 : c > from;
}

static int compare_case_range(const void* key, const void* entry) {
    uint32_t c = *(const uint32_t*)key;
    const multigen_case_range_t* r = entry;
    return c < r->first ? -1 : c > r->last;
}

static bool in_ranges(const multigen_case_range_t* ranges, size_t n, uint32_t c) {
    return bsearch(&c, ranges, n, sizeof *ranges, compare_case_range) != NULL;
}

#define MGEN_COUNT(a) (sizeof(a) / sizeof((a)[0]))

static size_t utf8_encode(uint32_t c, char* out) {
    if (c < 0x80) return out[0] = (char)c, 1;
    if (c < 0x800) return out[0] = (char)(0xC0 | c >> 6), out[1] = (char)(0x80 | (c & 0x3F)), 2;
    if (c < 0x10000) {
        out[0] = (char)(0xE0 | c >> 12), out[1] = (char)(0x80 | ((c >> 6) & 0x3F)), out[2] = (char)(0x80 | (c & 0x3F));
        return 3;
    }
    out[0] = (char)(0xF0 | c >> 18), out[1] = (char)(0x80 | ((c >> 12) & 0x3F));
    out[2] = (char)(0x80 | ((c >> 6) & 0x3F)), out[3] = (char)(0x80 | (c & 0x3F));
    return 4;
}

// CPython's handle_capital_sigma: U+03A3 at p is final when, skipping case-ignorable code points,
// the previous one is cased and no following one is.
static bool is_final_sigma(const char* s, const char* p, size_t sigma_bytes) {
    unsigned c = 0;
    bool found = false;
    for (const char* q = p; q > s;) {
        do q--; while (q > s && ((unsigned char)*q & 0xC0) == 0x80);
        utf8_decode(q, &c);
        if (!in_ranges(multigen_case_ignorable_ranges, MGEN_COUNT(multigen_case_ignorable_ranges), c)) {
            found = true;
            break;
        }
    }
    if (!found || !in_ranges(multigen_cased_ranges, MGEN_COUNT(multigen_cased_ranges), c)) return false;
    for (const char* q = p + sigma_bytes; *q;) {
        q += utf8_decode(q, &c);
        if (!in_ranges(multigen_case_ignorable_ranges, MGEN_COUNT(multigen_case_ignorable_ranges), c)) {
            return !in_ranges(multigen_cased_ranges, MGEN_COUNT(multigen_cased_ranges), c);
        }
    }
    return true;
}

// Map every code point through table; out NULL only measures. Returns the byte length.
static size_t case_convert(const char* s, const multigen_case_map_t* table, size_t n, bool lower, char* out) {
    size_t len = 0;
    char buf[4];
    for (const char* p = s; *p;) {
        unsigned char ascii = (unsigned char)*p;
        if (ascii < 0x80) {
            // ASCII maps only A-Z and a-z, so skip the table.
            if (out) out[len] = (char)(lower ? (ascii >= 'A' && ascii <= 'Z' ? ascii + 32 : ascii)
                                             : (ascii >= 'a' && ascii <= 'z' ? ascii - 32 : ascii));
            len++;
            p++;
            continue;
        }
        unsigned c;
        size_t step = utf8_decode(p, &c);
        const multigen_case_map_t* m = NULL;
        uint32_t sigma = 0;
        bool valid = step > 1 || c < 0x80;  // An invalid byte is copied, never case-mapped.
        if (valid && lower && c == 0x3A3) {
            sigma = is_final_sigma(s, p, step) ? 0x3C2 : 0x3C3;
        } else if (valid) {
            uint32_t key = c;
            m = bsearch(&key, table, n, sizeof *table, compare_case_map);
        }
        if (sigma || m) {
            const uint32_t* to = m ? m->to : &sigma;
            for (int i = 0; i < 3 && to[i]; i++) {
                size_t k = utf8_encode(to[i], buf);
                if (out) memcpy(out + len, buf, k);
                len += k;
                if (!m) break;
            }
        } else {
            if (out) memcpy(out + len, p, step);
            len += step;
        }
        p += step;
    }
    return len;
}

static char* case_string(const char* s, bool lower) {
    const multigen_case_map_t* table = lower ? multigen_lower_map : multigen_upper_map;
    size_t n = lower ? MGEN_COUNT(multigen_lower_map) : MGEN_COUNT(multigen_upper_map);
    size_t len = case_convert(s, table, n, lower, NULL);
    char* r = malloc(len + 1);
    if (!r) mgen_throw(MGEN_ERROR_MEMORY, "Failed to allocate string");
    case_convert(s, table, n, lower, r);
    r[len] = '\0';
    return r;
}

char* multigen_str_upper(const char* s) { return case_string(s, false); }
char* multigen_str_lower(const char* s) { return case_string(s, true); }

long long multigen_str_len(const char* s) {
    long long n = 0;
    unsigned cp;
    for (const char* p = s; *p; p += utf8_decode(p, &cp)) n++;
    return n;
}

// Byte offset of code point index i (0 <= i <= len).
static size_t cp_offset(const char* s, long long i) {
    const char* p = s;
    unsigned cp;
    while (i-- > 0 && *p) p += utf8_decode(p, &cp);
    return (size_t)(p - s);
}

static char* dup_range(const char* s, size_t n) {
    char* r = malloc(n + 1);
    if (!r) mgen_throw(MGEN_ERROR_MEMORY, "Failed to allocate string");
    memcpy(r, s, n);
    r[n] = '\0';
    return r;
}

// True if the code point at p is in chars (a UTF-8 string), or is whitespace when chars is NULL.
static bool strip_match(const char* chars, unsigned c) {
    if (!chars) return py_isspace(c);
    unsigned x;
    for (const char* q = chars; *q;) {
        q += utf8_decode(q, &x);
        if (x == c) return true;
    }
    return false;
}

// left/right select lstrip, rstrip or strip.
static char* strip_impl(const char* s, const char* chars, bool left, bool right) {
    const char* start = s;
    unsigned c;
    if (left) {
        while (*start) {
            size_t n = utf8_decode(start, &c);
            if (!strip_match(chars, c)) break;
            start += n;
        }
    }
    const char* end = start + strlen(start);
    if (right) {
        // Scan forward, remembering where the trailing run of strippable code points began.
        const char* run = end;
        for (const char* p = start; *p;) {
            size_t n = utf8_decode(p, &c);
            if (strip_match(chars, c)) {
                if (run == end) run = p;
            } else {
                run = end;
            }
            p += n;
        }
        end = run;
    }
    return dup_range(start, (size_t)(end - start));
}

char* multigen_str_strip(const char* s) { return strip_impl(s, NULL, true, true); }
char* multigen_str_lstrip(const char* s) { return strip_impl(s, NULL, true, false); }
char* multigen_str_rstrip(const char* s) { return strip_impl(s, NULL, false, true); }
char* multigen_str_strip_chars(const char* s, const char* chars) { return strip_impl(s, chars, true, true); }
char* multigen_str_lstrip_chars(const char* s, const char* chars) { return strip_impl(s, chars, true, false); }
char* multigen_str_rstrip_chars(const char* s, const char* chars) { return strip_impl(s, chars, false, true); }

long long multigen_str_find_range(const char* s, const char* sub, long long start, long long end) {
    // CPython's ADJUST_INDICES, then "not found" when the window is shorter than sub.
    long long len = multigen_str_len(s);
    if (end > len) end = len;
    else if (end < 0 && (end += len) < 0) end = 0;
    if (start < 0 && (start += len) < 0) start = 0;
    if (end - start < multigen_str_len(sub)) return -1;
    size_t from = cp_offset(s, start), to = cp_offset(s, end), sub_bytes = strlen(sub);
    // Step by code point, so a match never starts inside a multi-byte character.
    unsigned cp;
    long long index = start;
    for (size_t i = from; i + sub_bytes <= to; i += utf8_decode(s + i, &cp), index++) {
        if (memcmp(s + i, sub, sub_bytes) == 0) return index;
        if (!s[i]) break;
    }
    return -1;
}

long long multigen_str_find(const char* s, const char* sub) {
    return multigen_str_find_range(s, sub, 0, LLONG_MAX);
}

bool multigen_str_startswith(const char* s, const char* prefix) {
    return strncmp(s, prefix, strlen(prefix)) == 0;
}

bool multigen_str_endswith(const char* s, const char* suffix) {
    size_t n = strlen(s), m = strlen(suffix);
    return m <= n && memcmp(s + n - m, suffix, m) == 0;
}

long long multigen_str_count(const char* s, const char* sub) {
    size_t m = strlen(sub);
    if (m == 0) {
        return multigen_str_len(s) + 1;  // Python counts the gap before every code point and at the end.
    }
    long long count = 0;
    for (const char* hit = strstr(s, sub); hit; hit = strstr(hit + m, sub)) {
        count++;
    }
    return count;
}

char* multigen_str_join(const char* sep, const char* const* items, size_t n) {
    size_t sep_n = strlen(sep), total = 1;
    for (size_t i = 0; i < n; i++) {
        total += strlen(items[i]) + (i ? sep_n : 0);
    }
    char* out = malloc(total);
    if (!out) {
        abort();
    }
    char* w = out;
    for (size_t i = 0; i < n; i++) {
        if (i) {
            memcpy(w, sep, sep_n);
            w += sep_n;
        }
        size_t len = strlen(items[i]);
        memcpy(w, items[i], len);
        w += len;
    }
    *w = '\0';
    return out;
}

char* multigen_str_replace_count(const char* s, const char* old, const char* new_str, long long count) {
    size_t old_n = strlen(old), new_n = strlen(new_str), n = strlen(s);
    if (count < 0) count = LLONG_MAX;
    // Worst case: every position matches (an empty old inserts before every code point and at the end).
    size_t slots = old_n ? n / old_n : n + 1;
    size_t cap = n + slots * new_n + 1;
    char* r = malloc(cap);
    if (!r) mgen_throw(MGEN_ERROR_MEMORY, "Failed to allocate string");
    char* w = r;
    const char* p = s;
    unsigned cp;
    while (*p || (old_n == 0 && count > 0)) {
        if (count > 0 && strncmp(p, old, old_n) == 0) {
            memcpy(w, new_str, new_n), w += new_n;
            count--;
            if (old_n) {
                p += old_n;
                continue;
            }
            if (!*p) break;
        }
        if (!*p) break;
        size_t step = utf8_decode(p, &cp);
        memcpy(w, p, step), w += step, p += step;
    }
    *w = '\0';
    return r;
}

char* multigen_str_replace(const char* s, const char* old, const char* new_str) {
    return multigen_str_replace_count(s, old, new_str, -1);
}

multigen_string_array_t* multigen_str_split(const char* s, const char* sep) {
    if (sep && !*sep) mgen_raise(MGEN_ERROR_VALUE, "empty separator");
    multigen_string_array_t* result = multigen_string_array_new();
    if (!result) mgen_throw(MGEN_ERROR_MEMORY, "Failed to allocate list");
    unsigned c;
    if (sep) {
        // Exact separator: every occurrence splits, so empty fields are kept.
        size_t sep_n = strlen(sep);
        const char* field = s;
        for (const char* hit; (hit = strstr(field, sep)) != NULL; field = hit + sep_n) {
            multigen_string_array_add(result, dup_range(field, (size_t)(hit - field)));
        }
        multigen_string_array_add(result, multigen_strdup(field));
        return result;
    }
    // No separator: runs of whitespace split, and no field is empty.
    const char* p = s;
    const char* word = NULL;
    while (*p) {
        size_t n = utf8_decode(p, &c);
        if (py_isspace(c)) {
            if (word) multigen_string_array_add(result, dup_range(word, (size_t)(p - word)));
            word = NULL;
        } else if (!word) {
            word = p;
        }
        p += n;
    }
    if (word) multigen_string_array_add(result, dup_range(word, (size_t)(p - word)));
    return result;
}

size_t multigen_str_char_width(const char* p) {
    unsigned cp;
    return utf8_decode(p, &cp);
}

char* multigen_str_char_at(const char* p) {
    return dup_range(p, multigen_str_char_width(p));
}

char* multigen_str_index(const char* s, long long index) {
    long long size = multigen_str_len(s);
    if (index < 0) index += size;
    if (index < 0 || index >= size) mgen_raise(MGEN_ERROR_INDEX, "string index out of range");
    const char* p = s + cp_offset(s, index);
    unsigned cp;
    return dup_range(p, utf8_decode(p, &cp));
}

static long long clamp_bound(long long bound, long long size) {
    if (bound < 0) {
        bound += size;
        return bound < 0 ? 0 : bound;
    }
    return bound > size ? size : bound;
}

char* multigen_str_slice(const char* s, long long start, long long stop) {
    long long size = multigen_str_len(s);
    start = clamp_bound(start, size);
    stop = clamp_bound(stop, size);
    if (stop <= start) return multigen_strdup("");
    size_t from = cp_offset(s, start);
    return dup_range(s + from, cp_offset(s + from, stop - start));
}

char* multigen_str_slice_step(const char* s, bool has_start, long long start, bool has_stop, long long stop,
                              long long step) {
    long long size = multigen_str_len(s);
    long long first;
    long long count = multigen_slice_adjust(size, has_start, start, has_stop, stop, step, &first);
    // Byte offset of each code point, so a negative step can walk backwards.
    size_t* offsets = malloc((size_t)(size + 1) * sizeof *offsets);
    char* out = malloc((size_t)count * 4 + 1);
    if (!offsets || !out) {
        abort();
    }
    size_t at = 0;
    for (long long i = 0; i < size; i++) {
        unsigned cp;
        offsets[i] = at;
        at += utf8_decode(s + at, &cp);
    }
    offsets[size] = at;
    char* end = out;
    for (long long k = 0; k < count; k++) {
        long long i = first + k * step;
        size_t n = offsets[i + 1] - offsets[i];
        memcpy(end, s + offsets[i], n);
        end += n;
    }
    *end = '\0';
    free(offsets);
    return out;
}

// F-string support functions

char* multigen_int_to_string(long long value) {
    // Allocate enough space for the string representation
    // Max is 20 chars (-9223372036854775808) + null terminator
    char* result = malloc(21);
    if (!result) {
        MGEN_SET_ERROR(MGEN_ERROR_MEMORY, "Failed to allocate memory for int to string");
        return NULL;
    }
    snprintf(result, 21, "%lld", value);
    return result;
}

long long multigen_str_to_int(const char* s) {
    const char* p = s;
    while (isspace((unsigned char)*p)) {
        p++;
    }
    bool negative = *p == '-';
    if (*p == '+' || *p == '-') {
        p++;
    }
    unsigned long long value = 0;
    unsigned long long limit = negative ? (unsigned long long)LLONG_MAX + 1 : (unsigned long long)LLONG_MAX;
    bool overflow = false;
    int digits = 0;
    for (;; p++) {
        if (isdigit((unsigned char)*p)) {
            unsigned digit = (unsigned)(*p - '0');
            if (value > (limit - digit) / 10) {
                overflow = true;
            } else {
                value = value * 10 + digit;
            }
            digits++;
        } else if (!(*p == '_' && digits > 0 && isdigit((unsigned char)p[1]))) {
            break;
        }
    }
    while (isspace((unsigned char)*p)) {
        p++;
    }
    char message[256];
    if (digits == 0 || *p != '\0') {
        multigen_sb_t sb = {0};
        multigen_sb_str_repr(&sb, s);
        char* shown = multigen_sb_finish(&sb);
        size_t length = strlen(shown);
        snprintf(message, sizeof(message), "invalid literal for int() with base 10: %.200s", shown);
        free(shown);
        // CPython cuts the literal at 200 characters; this cuts bytes.
        (length <= 200 ? mgen_raise : mgen_throw)(MGEN_ERROR_VALUE, message);
    }
    if (overflow) {
        snprintf(message, sizeof(message), "int() of '%s' needs more than 64 bits", s);
        mgen_overflow(message);
    }
    return negative ? (long long)(0 - value) : (long long)value;
}

char* multigen_float_to_string(double value) {
    // Allocate enough space for float representation
    // Use 32 chars to handle most float values
    char* result = malloc(32);
    if (!result) {
        MGEN_SET_ERROR(MGEN_ERROR_MEMORY, "Failed to allocate memory for float to string");
        return NULL;
    }
    snprintf(result, 32, "%g", value);  // %g removes trailing zeros
    return result;
}

const char* multigen_bool_to_string(bool value) {
    // Return static strings - no need to free
    return value ? "true" : "false";
}

char* multigen_sprintf_string(const char* format, ...) {
    if (!format) {
        return multigen_strdup("");
    }

    va_list args, args_copy;
    va_start(args, format);

    // Make a copy for the second pass
    va_copy(args_copy, args);

    // Determine required size
    int size = vsnprintf(NULL, 0, format, args);
    va_end(args);

    if (size < 0) {
        va_end(args_copy);
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Failed to format string");
        return NULL;
    }

    // Allocate buffer
    char* result = malloc(size + 1);
    if (!result) {
        va_end(args_copy);
        MGEN_SET_ERROR(MGEN_ERROR_MEMORY, "Failed to allocate memory for formatted string");
        return NULL;
    }

    // Format the string
    vsnprintf(result, size + 1, format, args_copy);
    va_end(args_copy);

    return result;
}

char* multigen_str_concat(const char* str1, const char* str2) {
    if (!str1 || !str2) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Cannot concatenate NULL strings");
        return NULL;
    }

    // Calculate total length needed
    size_t len1 = strlen(str1);
    size_t len2 = strlen(str2);
    size_t total_len = len1 + len2 + 1;  // +1 for null terminator

    // Allocate memory for concatenated string
    char* result = malloc(total_len);
    if (!result) {
        MGEN_SET_ERROR(MGEN_ERROR_MEMORY, "Failed to allocate memory for string concatenation");
        return NULL;
    }

    // Copy first string
    strcpy(result, str1);
    // Append second string
    strcat(result, str2);

    return result;
}


// ---- repr() text for printing containers ----

static void sb_write(multigen_sb_t* sb, const char* s, size_t n) {
    if (sb->len + n + 1 > sb->cap) {
        size_t cap = sb->cap ? sb->cap : 64;
        while (cap < sb->len + n + 1) {
            cap *= 2;
        }
        char* data = realloc(sb->data, cap);
        if (!data) {
            abort();
        }
        sb->data = data;
        sb->cap = cap;
    }
    memcpy(sb->data + sb->len, s, n);
    sb->len += n;
    sb->data[sb->len] = '\0';
}

void multigen_sb_puts(multigen_sb_t* sb, const char* s) {
    sb_write(sb, s, strlen(s));
}

void multigen_sb_int(multigen_sb_t* sb, long long value) {
    char buf[24];
    sb_write(sb, buf, (size_t)snprintf(buf, sizeof buf, "%lld", value));
}

void multigen_sb_str_repr(multigen_sb_t* sb, const char* s) {
    // CPython quotes with ' unless the text holds ' and no ".
    char quote = strchr(s, '\'') && !strchr(s, '"') ? '"' : '\'';
    sb_write(sb, &quote, 1);
    for (const char* p = s; *p;) {
        unsigned c;
        size_t n = utf8_decode(p, &c);
        char buf[12];
        if (c == (unsigned char)quote || c == '\\') {
            buf[0] = '\\';
            buf[1] = (char)c;
            sb_write(sb, buf, 2);
        } else if (c == '\t' || c == '\n' || c == '\r') {
            sb_write(sb, c == '\t' ? "\\t" : c == '\n' ? "\\n" : "\\r", 2);
        } else if (c < 0x20 || c == 0x7F) {
            sb_write(sb, buf, (size_t)snprintf(buf, sizeof buf, "\\x%02x", c));
        } else if (c >= 0x80 && in_ranges(multigen_nonprintable_ranges, MGEN_COUNT(multigen_nonprintable_ranges), c)) {
            int k = c <= 0xFF     ? snprintf(buf, sizeof buf, "\\x%02x", c)
                    : c <= 0xFFFF ? snprintf(buf, sizeof buf, "\\u%04x", c)
                                  : snprintf(buf, sizeof buf, "\\U%08x", c);
            sb_write(sb, buf, (size_t)k);
        } else {
            sb_write(sb, p, n);
        }
        p += n;
    }
    sb_write(sb, &quote, 1);
}

char* multigen_sb_finish(multigen_sb_t* sb) {
    if (!sb->data) {
        sb_write(sb, "", 0);
    }
    return sb->data;
}
