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
    // ASCII text keeps its length; the first other byte leaves this for the table.
    size_t size = strlen(s);
    char* ascii = malloc(size + 1);
    if (!ascii) mgen_throw(MGEN_ERROR_MEMORY, "Failed to allocate string");
    unsigned char seen = 0;
    const unsigned char first = lower ? 'A' : 'a';
    for (size_t i = 0; i < size; i++) {
        unsigned char c = (unsigned char)s[i];
        seen |= c;
        ascii[i] = (char)(c ^ ((unsigned char)(c - first) < 26 ? 0x20 : 0));
    }
    ascii[size] = '\0';
    if (seen < 0x80) return ascii;
    free(ascii);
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

// The number of ASCII bytes at the start of s, up to size.
static size_t ascii_prefix(const char* s, size_t size) {
    size_t i = 0;
    for (; i + 8 <= size; i += 8) {
        uint64_t word;
        memcpy(&word, s + i, 8);
        if (word & 0x8080808080808080u) break;
    }
    while (i < size && !(s[i] & 0x80)) i++;
    return i;
}

long long multigen_str_len(const char* s) {
    size_t ascii = ascii_prefix(s, strlen(s));
    long long n = (long long)ascii;
    unsigned cp;
    for (const char* p = s + ascii; *p; p += utf8_decode(p, &cp)) n++;
    return n;
}

// The code points in the first size bytes of s.
static long long cp_count(const char* s, size_t size) {
    size_t at = ascii_prefix(s, size);
    long long n = (long long)at;
    unsigned cp;
    for (; at < size; at += utf8_decode(s + at, &cp)) n++;
    return n;
}

// Byte offset of code point index i (0 <= i <= len).
static size_t cp_offset(const char* s, long long i) {
    size_t ascii = i > 16 ? ascii_prefix(s, strnlen(s, (size_t)i)) : 0;
    const char* p = s + ascii;
    i -= (long long)ascii;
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
    while (right && end > start) {
        const char* last = end - 1;
        while (last > start && (*last & 0xC0) == 0x80) last--;
        utf8_decode(last, &c);
        if (!strip_match(chars, c)) break;
        end = last;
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
    if (start >= 0 && end == LLONG_MAX && *sub) {
        const char* from = s + cp_offset(s, start);
        const char* hit = strstr(from, sub);
        return hit ? start + cp_count(from, (size_t)(hit - from)) : -1;
    }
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

const char* multigen_str_split_next(const char** rest, const char* sep, size_t* size) {
    const char* field = *rest;
    if (!field) return NULL;
    if (sep) {
        // Exact separator: every occurrence splits, so empty fields are kept.
        if (!*sep) mgen_raise(MGEN_ERROR_VALUE, "empty separator");
        const char* hit = sep[1] ? strstr(field, sep) : strchr(field, *sep);
        *size = hit ? (size_t)(hit - field) : strlen(field);
        *rest = hit ? hit + strlen(sep) : NULL;
        return field;
    }
    // No separator: runs of whitespace split, and no field is empty.
    unsigned c;
    size_t width;
    while (*field && (width = utf8_decode(field, &c), py_isspace(c))) field += width;
    const char* end = field;
    while (*end && (width = utf8_decode(end, &c), !py_isspace(c))) end += width;
    *size = (size_t)(end - field);
    *rest = end;
    return end == field ? NULL : field;
}

size_t multigen_str_char_width(const char* p) {
    unsigned cp;
    return utf8_decode(p, &cp);
}

char* multigen_str_char_at(const char* p) {
    return dup_range(p, multigen_str_char_width(p));
}

char mgen_ascii_chars[256];

bool mgen_nul_seen = false;

int mgen_order_with_nul(const char* a, const char* b) {
    while (*a && *a == *b) a++, b++;
    // C0 starts a NUL, which comes before every other character and after the end of a text.
    int x = (unsigned char)*a == 0xC0 ? 1 : (unsigned char)*a * 2;
    int y = (unsigned char)*b == 0xC0 ? 1 : (unsigned char)*b * 2;
    return x - y;
}

void multigen_text_write(FILE* f, const char* text) {
    for (const char* nul; mgen_nul_seen && (nul = strstr(text, MGEN_NUL)); text = nul + 2) {
        fwrite(text, 1, (size_t)(nul - text), f);
        fputc(0, f);
    }
    fputs(text, f);
}

int multigen_printf(FILE* f, const char* format, ...) {
    va_list args;
    va_start(args, format);
    int size;
    if (!mgen_nul_seen) {
        size = vfprintf(f, format, args);
    } else {
        va_list again;
        va_copy(again, args);
        size = vsnprintf(NULL, 0, format, again);
        va_end(again);
        char* text = malloc((size_t)size + 1);
        if (!text) abort();
        vsnprintf(text, (size_t)size + 1, format, args);
        multigen_text_write(f, text);
        free(text);
    }
    va_end(args);
    return size;
}

// The character at p, as a string that is a constant or a temporary.
static const char* char_text(const char* p) {
    if (!(*p & 0x80)) return mgen_ascii_char(*p);
    char* made = multigen_str_char_at(p);
    mgen_temps_add(made, NULL);
    return made;
}

const char* multigen_str_index(const char* s, long long index) {
    if (index < 0) index += multigen_str_len(s);
    const char* p = index < 0 ? "" : s + cp_offset(s, index);
    if (!*p) mgen_raise(MGEN_ERROR_INDEX, "string index out of range");
    return char_text(p);
}

void mgen_text_measure(mgen_text_t* known, const char* s) {
    size_t bytes = known->text == s ? known->bytes : strlen(s);
    if (known->text != s) known->capacity = bytes;
    size_t ascii = ascii_prefix(s, bytes);
    known->text = s;
    known->bytes = bytes;
    known->length = (long long)ascii + (ascii < bytes ? multigen_str_len(s + ascii) : 0);
    known->at = (long long)ascii;
    known->offset = ascii;
}

// The character at a position that is in the text, found from the nearest one that is known.
const char* mgen_text_seek(mgen_text_t* known, long long index) {
    const char* s = known->text;
    if ((size_t)known->length == known->bytes) return s + index;
    if (index < known->at / 2) known->at = 0, known->offset = 0;
    unsigned cp;
    for (; known->at < index; known->at++) known->offset += utf8_decode(s + known->offset, &cp);
    for (; known->at > index; known->at--) {
        do known->offset--;
        while ((s[known->offset] & 0xC0) == 0x80);
    }
    return s + known->offset;
}

const char* mgen_text_index_wide(mgen_text_t* known, long long index) { return char_text(mgen_text_seek(known, index)); }

void mgen_text_append(char* volatile* slot, mgen_text_t* known, const char* more) {
    char* text = *slot;
    if (known->text != text) {
        known->text = text;
        known->bytes = known->capacity = strlen(text);
        known->length = -1;
        known->at = 0;
        known->offset = 0;
    }
    size_t added = strlen(more), bytes = known->bytes + added;
    bool within = more >= text && more <= text + known->bytes;  // `s += s`
    size_t from = within ? (size_t)(more - text) : 0;
    if (bytes > known->capacity) {
        known->capacity = bytes + bytes / 2;
        text = realloc(text, known->capacity + 1);
        if (!text) abort();
        known->text = *slot = text;
    }
    memmove(text + known->bytes, within ? text + from : more, added);
    text[bytes] = '\0';
    if (known->length >= 0) known->length += multigen_str_len(text + known->bytes);
    known->bytes = bytes;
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

char* mgen_text_slice(mgen_text_t* known, const char* s, long long start, long long stop) {
    long long size = mgen_text_len(known, s);
    start = clamp_bound(start, size);
    stop = clamp_bound(stop, size);
    if (stop <= start) return multigen_strdup("");
    const char* from = mgen_text_seek(known, start);
    return dup_range(from, (size_t)(mgen_text_seek(known, stop) - from));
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

// Write value in base 10; out holds at least 21 bytes. Returns the length.
static size_t write_int(char* out, long long value) {
    char digits[20];
    size_t n = 0, len = 0;
    unsigned long long rest = value < 0 ? 0 - (unsigned long long)value : (unsigned long long)value;
    do {
        digits[n++] = (char)('0' + rest % 10);
    } while (rest /= 10);
    if (value < 0) out[len++] = '-';
    while (n) out[len++] = digits[--n];
    out[len] = '\0';
    return len;
}

char* multigen_int_to_string(long long value) {
    // Allocate enough space for the string representation
    // Max is 20 chars (-9223372036854775808) + null terminator
    char* result = malloc(21);
    if (!result) {
        MGEN_SET_ERROR(MGEN_ERROR_MEMORY, "Failed to allocate memory for int to string");
        return NULL;
    }
    write_int(result, value);
    return result;
}

// What int() and float() skip: str.isspace() without U+001C to U+001F.
static const char* skip_spaces(const char* p) {
    unsigned c;
    for (size_t n; (n = utf8_decode(p, &c), py_isspace(c) && (c < 0x1C || c > 0x1F)); p += n) {}
    return p;
}

// Python reads the decimal digits of every script; only 0-9 are translated.
static void stop_at_other_digits(const char* s, const char* type) {
    char message[64];
    for (unsigned c; *s;) {
        s += utf8_decode(s, &c);
        if (c < 0x80 || !in_ranges(multigen_decimal_ranges, MGEN_COUNT(multigen_decimal_ranges), c)) continue;
        snprintf(message, sizeof message, "%s() of a str with digits other than 0-9", type);
        mgen_unsupported(message);
    }
}

long long multigen_str_to_int(const char* s) {
    const char* p = skip_spaces(s);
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
    p = skip_spaces(p);
    char message[256];
    if (digits == 0 || *p != '\0') {
        stop_at_other_digits(s, "int");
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

// vsnprintf for a format of texts and %s alone, which most f-strings give; NULL for another format.
static char* join_format(const char* format, va_list sizes, va_list texts) {
    size_t size = 0;
    for (const char* p = format; *p; p++, size++) {
        if (*p != '%') continue;
        if (*++p != 's') return NULL;
        size += strlen(va_arg(sizes, const char*)) - 1;
    }
    char* made = malloc(size + 1);
    if (!made) mgen_throw(MGEN_ERROR_MEMORY, "Failed to allocate string");
    char* to = made;
    for (const char* p = format; *p; p++) {
        if (*p != '%') {
            *to++ = *p;
            continue;
        }
        const char* text = va_arg(texts, const char*);
        size_t n = strlen(text);
        memcpy(to, text, n);
        to += n;
        p++;
    }
    *to = '\0';
    return made;
}

char* multigen_sprintf_string(const char* format, ...) {
    if (!format) {
        return multigen_strdup("");
    }

    va_list args, args_copy;
    va_start(args, format);
    va_copy(args_copy, args);
    char* joined = join_format(format, args, args_copy);
    va_end(args);
    va_end(args_copy);
    if (joined) return joined;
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
    sb_write(sb, buf, write_int(buf, value));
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

// ---- Predicates, case by word, padding, searches from the right and splits. ----

#define MGEN_IN(table, c) in_ranges(table, MGEN_COUNT(table), c)

static bool is_upper(unsigned c) { return c < 0x80 ? c >= 'A' && c <= 'Z' : MGEN_IN(multigen_isupper_ranges, c); }
static bool is_lower(unsigned c) { return c < 0x80 ? c >= 'a' && c <= 'z' : MGEN_IN(multigen_islower_ranges, c); }
static bool is_titlecase(unsigned c) { return c >= 0x80 && MGEN_IN(multigen_titlecase_ranges, c); }
static bool is_alpha(unsigned c) { return c < 0x80 ? is_upper(c) || is_lower(c) : MGEN_IN(multigen_alpha_ranges, c); }
static bool is_ascii_digit(unsigned c) { return c >= '0' && c <= '9'; }
static bool is_decimal(unsigned c) { return c < 0x80 ? is_ascii_digit(c) : MGEN_IN(multigen_decimal_ranges, c); }
static bool is_digit(unsigned c) { return c < 0x80 ? is_ascii_digit(c) : MGEN_IN(multigen_digit_ranges, c); }
static bool is_numeric(unsigned c) { return c < 0x80 ? is_ascii_digit(c) : MGEN_IN(multigen_numeric_ranges, c); }
static bool is_alnum(unsigned c) { return is_alpha(c) || is_numeric(c) || is_digit(c); }

static bool every(const char* s, bool (*holds)(unsigned)) {
    unsigned c;
    if (!*s) return false;
    while (*s) {
        s += utf8_decode(s, &c);
        if (!holds(c)) return false;
    }
    return true;
}

bool multigen_str_isalpha(const char* s) { return every(s, is_alpha); }
bool multigen_str_isdecimal(const char* s) { return every(s, is_decimal); }
bool multigen_str_isdigit(const char* s) { return every(s, is_digit); }
bool multigen_str_isnumeric(const char* s) { return every(s, is_numeric); }
bool multigen_str_isalnum(const char* s) { return every(s, is_alnum); }
bool multigen_str_isspace(const char* s) { return every(s, py_isspace); }

bool multigen_str_isascii(const char* s) {
    while (*s && ((unsigned char)*s < 0x80 || strncmp(s, MGEN_NUL, 2) == 0)) s += *s & 0x80 ? 2 : 1;
    return !*s;
}

// Every cased code point is of the wanted case, and there is one.
static bool one_case(const char* s, bool (*wanted)(unsigned), bool (*other)(unsigned)) {
    bool found = false;
    for (unsigned c; *s;) {
        s += utf8_decode(s, &c);
        if (other(c) || is_titlecase(c)) return false;
        found = found || wanted(c);
    }
    return found;
}

bool multigen_str_isupper(const char* s) { return one_case(s, is_upper, is_lower); }
bool multigen_str_islower(const char* s) { return one_case(s, is_lower, is_upper); }

bool multigen_str_istitle(const char* s) {
    bool found = false, in_word = false;
    for (unsigned c; *s;) {
        s += utf8_decode(s, &c);
        bool starts = is_upper(c) || is_titlecase(c), follows = !starts && is_lower(c);
        if (in_word ? starts : follows) return false;
        in_word = starts || follows;
        found = found || in_word;
    }
    return found;
}

typedef enum { TO_LOWER, TO_UPPER, TO_TITLE } case_t;

// Append the mapping of the code point at p, which is `step` bytes of s.
static void put_case(multigen_sb_t* sb, const char* s, const char* p, unsigned c, size_t step, case_t to) {
    if (c < 0x80 && step == 1) {
        char ascii = (char)(to == TO_LOWER ? (is_upper(c) ? c + 32 : c) : is_lower(c) ? c - 32 : c);
        sb_write(sb, &ascii, 1);
        return;
    }
    const multigen_case_map_t* m = NULL;
    uint32_t key = c, sigma = 0;
    if (step > 1) {
        if (to == TO_LOWER && c == 0x3A3) sigma = is_final_sigma(s, p, step) ? 0x3C2 : 0x3C3;
        if (to == TO_TITLE) m = bsearch(&key, multigen_title_map, MGEN_COUNT(multigen_title_map), sizeof *m, compare_case_map);
        if (to != TO_LOWER && !m) m = bsearch(&key, multigen_upper_map, MGEN_COUNT(multigen_upper_map), sizeof *m, compare_case_map);
        if (to == TO_LOWER && !sigma) m = bsearch(&key, multigen_lower_map, MGEN_COUNT(multigen_lower_map), sizeof *m, compare_case_map);
    }
    char buf[4];
    if (sigma) {
        sb_write(sb, buf, utf8_encode(sigma, buf));
    } else if (m) {
        for (int i = 0; i < 3 && m->to[i]; i++) sb_write(sb, buf, utf8_encode(m->to[i], buf));
    } else {
        sb_write(sb, p, step);
    }
}

char* multigen_str_title(const char* s) {
    multigen_sb_t sb = {0};
    bool in_word = false;
    unsigned c;
    size_t step;
    for (const char* p = s; *p; p += step) {
        step = utf8_decode(p, &c);
        put_case(&sb, s, p, c, step, in_word ? TO_LOWER : TO_TITLE);
        in_word = c < 0x80 ? is_alpha(c) : MGEN_IN(multigen_in_word_ranges, c);
    }
    return multigen_sb_finish(&sb);
}

char* multigen_str_capitalize(const char* s) {
    multigen_sb_t sb = {0};
    unsigned c;
    size_t step;
    for (const char* p = s; *p; p += step) {
        step = utf8_decode(p, &c);
        put_case(&sb, s, p, c, step, p == s ? TO_TITLE : TO_LOWER);
    }
    return multigen_sb_finish(&sb);
}

char* multigen_str_swapcase(const char* s) {
    multigen_sb_t sb = {0};
    unsigned c;
    size_t step;
    for (const char* p = s; *p; p += step) {
        step = utf8_decode(p, &c);
        if (is_upper(c)) put_case(&sb, s, p, c, step, TO_LOWER);
        else if (is_lower(c)) put_case(&sb, s, p, c, step, TO_UPPER);
        else sb_write(&sb, p, step);
    }
    return multigen_sb_finish(&sb);
}

static char* pad(const char* s, long long left, long long right, const char* fill) {
    unsigned c;
    size_t n = *fill ? utf8_decode(fill, &c) : 0;
    if (!n || fill[n]) mgen_raise(MGEN_ERROR_TYPE, "The fill character must be exactly one character long");
    multigen_sb_t sb = {0};
    while (left-- > 0) sb_write(&sb, fill, n);
    multigen_sb_puts(&sb, s);
    while (right-- > 0) sb_write(&sb, fill, n);
    return multigen_sb_finish(&sb);
}

char* multigen_str_ljust(const char* s, long long width, const char* fill) {
    return pad(s, 0, width - multigen_str_len(s), fill);
}

char* multigen_str_rjust(const char* s, long long width, const char* fill) {
    return pad(s, width - multigen_str_len(s), 0, fill);
}

char* multigen_str_center(const char* s, long long width, const char* fill) {
    long long space = width - multigen_str_len(s);
    long long left = space > 0 ? space / 2 + (space & width & 1) : 0;  // CPython's choice for an odd space.
    return pad(s, left, space - left, fill);
}

char* multigen_str_zfill(const char* s, long long width) {
    multigen_sb_t sb = {0};
    long long zeros = width - multigen_str_len(s);
    if (*s == '+' || *s == '-') sb_write(&sb, s++, 1);
    while (zeros-- > 0) sb_write(&sb, "0", 1);
    multigen_sb_puts(&sb, s);
    return multigen_sb_finish(&sb);
}

char* multigen_str_repeat(const char* s, long long count) {
    size_t n = strlen(s), times = count > 0 ? (size_t)count : 0;
    if (n && times > (SIZE_MAX - 1) / n) mgen_throw(MGEN_ERROR_MEMORY, "Failed to allocate string");
    char* r = malloc(n * times + 1);
    if (!r) mgen_throw(MGEN_ERROR_MEMORY, "Failed to allocate string");
    for (size_t i = 0; i < times; i++) memcpy(r + i * n, s, n);
    r[n * times] = '\0';
    return r;
}

char* multigen_str_removeprefix(const char* s, const char* prefix) {
    return multigen_strdup(multigen_str_startswith(s, prefix) ? s + strlen(prefix) : s);
}

char* multigen_str_removesuffix(const char* s, const char* suffix) {
    return dup_range(s, strlen(s) - (multigen_str_endswith(s, suffix) ? strlen(suffix) : 0));
}

long long multigen_str_rfind(const char* s, const char* sub, long long start, long long end) {
    long long found = -1, len = multigen_str_len(s);
    if (start < 0 && (start += len) < 0) start = 0;
    for (long long at; (at = multigen_str_find_range(s, sub, start, end)) >= 0; start = at + 1) found = at;
    return found;
}

static long long found_at(long long at) {
    if (at < 0) mgen_raise(MGEN_ERROR_VALUE, "substring not found");
    return at;
}

long long multigen_str_index_of(const char* s, const char* sub, long long start, long long end) {
    return found_at(multigen_str_find_range(s, sub, start, end));
}

long long multigen_str_rindex(const char* s, const char* sub, long long start, long long end) {
    return found_at(multigen_str_rfind(s, sub, start, end));
}

static void add_field(multigen_fields_t* fields, const char* start, const char* end) {
    if (fields->count == fields->capacity) {
        fields->capacity = fields->capacity ? fields->capacity * 2 : 8;
        multigen_field_t* items = realloc(fields->items, fields->capacity * sizeof *items);
        if (!items) mgen_throw(MGEN_ERROR_MEMORY, "Failed to allocate string");
        fields->items = items;
    }
    fields->items[fields->count++] = (multigen_field_t){start, (size_t)(end - start)};
}

multigen_fields_t multigen_str_split_max(const char* s, const char* sep, long long max) {
    multigen_fields_t fields = {0};
    size_t size;
    unsigned c;
    while (max < 0 || (long long)fields.count < max) {
        const char* field = multigen_str_split_next(&s, sep, &size);
        if (!field) return fields;
        add_field(&fields, field, field + size);
    }
    if (!s) return fields;
    if (sep && !*sep) mgen_raise(MGEN_ERROR_VALUE, "empty separator");
    while (!sep && *s && (size = utf8_decode(s, &c), py_isspace(c))) s += size;
    if (sep || *s) add_field(&fields, s, s + strlen(s));
    return fields;
}

// The start of the code point that ends at `end`.
static const char* step_back(const char* s, const char* end) {
    do end--; while (end > s && ((unsigned char)*end & 0xC0) == 0x80);
    return end;
}

static const char* skip_back(const char* s, const char* end, bool spaces) {
    unsigned c;
    while (end > s && (utf8_decode(step_back(s, end), &c), py_isspace(c) == spaces)) end = step_back(s, end);
    return end;
}

multigen_fields_t multigen_str_rsplit(const char* s, const char* sep, long long max) {
    multigen_fields_t fields = {0};
    const char* end = s + strlen(s);
    size_t n = sep ? strlen(sep) : 0;
    if (sep && !n) mgen_raise(MGEN_ERROR_VALUE, "empty separator");
    if (!sep) end = skip_back(s, end, true);
    while (max < 0 || (long long)fields.count < max) {
        const char* start = end;
        if (sep) {
            while (start > s && !((size_t)(end - start) >= n && memcmp(start, sep, n) == 0)) start--;
            if ((size_t)(end - start) < n || memcmp(start, sep, n) != 0) break;
            add_field(&fields, start + n, end);
            end = start;
        } else {
            start = skip_back(s, end, false);
            if (start == end) break;
            add_field(&fields, start, end);
            end = skip_back(s, start, true);
        }
    }
    if (sep || end > s) add_field(&fields, s, end);
    for (size_t i = 0; i < fields.count / 2; i++) {
        multigen_field_t held = fields.items[i];
        fields.items[i] = fields.items[fields.count - 1 - i];
        fields.items[fields.count - 1 - i] = held;
    }
    return fields;
}

multigen_fields_t multigen_str_splitlines(const char* s, bool keep_ends) {
    multigen_fields_t fields = {0};
    const char* start = s;
    unsigned c;
    while (*s) {
        const char* end = s;
        s += utf8_decode(s, &c);
        if (!((c >= 0x0A && c <= 0x0D) || (c >= 0x1C && c <= 0x1E) || c == 0x85 || c == 0x2028 || c == 0x2029)) continue;
        if (c == '\r' && *s == '\n') s++;
        add_field(&fields, start, keep_ends ? s : end);
        start = s;
    }
    if (start != s) add_field(&fields, start, s);
    return fields;
}

static const char* digits_end(const char* p) {
    const char* start = p;
    while (is_ascii_digit((unsigned char)*p) || (*p == '_' && p > start && is_ascii_digit((unsigned char)p[1]))) p++;
    return p;
}

// The end of a decimal float at p, as Python's float() reads it, or NULL.
static const char* float_end(const char* p) {
    if (*p == '+' || *p == '-') p++;
    static const char* const words[] = {"infinity", "inf", "nan"};
    for (size_t i = 0; i < MGEN_COUNT(words); i++) {
        size_t n = 0;
        while (words[i][n] && (p[n] | 0x20) == words[i][n]) n++;
        if (!words[i][n]) return p + n;
    }
    const char* whole = digits_end(p);
    bool digits = whole > p;
    p = whole;
    if (*p == '.') {
        const char* fraction = digits_end(++p);
        digits = digits || fraction > p;
        p = fraction;
    }
    if (!digits) return NULL;
    if (*p == 'e' || *p == 'E') {
        const char* exponent = p + 1;
        if (*exponent == '+' || *exponent == '-') exponent++;
        if (digits_end(exponent) > exponent) p = digits_end(exponent);
    }
    return p;
}

double multigen_str_to_float(const char* s) {
    const char* start = skip_spaces(s);
    const char* end = float_end(start);
    if (!end || *skip_spaces(end)) {
        stop_at_other_digits(s, "float");
        multigen_sb_t sb = {0};
        multigen_sb_puts(&sb, "could not convert string to float: ");
        multigen_sb_str_repr(&sb, s);
        char* message = multigen_sb_finish(&sb);
        mgen_temps_add(message, NULL);
        mgen_raise(MGEN_ERROR_VALUE, message);
    }
    char* text = dup_range(start, (size_t)(end - start));
    char* to = text;
    for (const char* from = text; *from; from++)
        if (*from != '_') *to++ = *from;
    *to = '\0';
    double value = strtod(text, NULL);
    free(text);
    return value;
}
