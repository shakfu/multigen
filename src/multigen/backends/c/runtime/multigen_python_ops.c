/**
 * MultiGen Runtime Library - Python-specific Operations Implementation
 */

#include "multigen_python_ops.h"
#include "multigen_string_ops.h"
#include <math.h>
#include <limits.h>
#include <float.h>

// Global exception state
multigen_exception_t multigen_current_exception = {MGEN_OK, "", ""};

char* multigen_float_repr(double x, char* buf) {
    if (isnan(x)) {
        strcpy(buf, "nan");
        return buf;
    }
    if (x == floor(x) && fabs(x) < 1e16) {
        snprintf(buf, 32, "%.1f", x);
        return buf;
    }
    // Python uses exponent notation from 1e16; %g switches once the exponent reaches the precision.
    int sci = fabs(x) >= 1e16;
    for (int p = 1; p <= 17; p++) {
        snprintf(buf, 32, sci ? "%.*e" : "%.*g", sci ? p - 1 : p, x);
        if (strtod(buf, NULL) == x) break;
    }
    return buf;
}

// Code points in UTF-8 text: Python measures width and precision in them, not bytes.
static size_t utf8_len(const char* s, size_t n) {
    size_t count = 0;
    for (size_t i = 0; i < n; i++) {
        if (((unsigned char)s[i] & 0xC0) != 0x80) count++;
    }
    return count;
}

// buf holds body_bytes of formatted magnitude. Pad it in place to width code points, adding sign.
static char* format_pad(int negative, char* buf, size_t body_bytes, char fill, char align, int width, size_t cap) {
    size_t sign = negative ? 1 : 0;
    size_t len = sign + utf8_len(buf, body_bytes);
    size_t pad = width > 0 && (size_t)width > len ? (size_t)width - len : 0;
    size_t left = align == '<' ? 0 : align == '^' ? pad / 2 : pad;
    size_t right = pad - left;
    if (sign + body_bytes + pad + 1 > cap) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Formatted value exceeds its buffer");
        buf[0] = '\0';
        return buf;
    }
    memmove(buf + sign + left, buf, body_bytes);
    if (align == '=') {
        if (negative) buf[0] = '-';
        memset(buf + sign, fill, left);
    } else {
        memset(buf, fill, left);
        if (negative) buf[left] = '-';
    }
    memset(buf + sign + left + body_bytes, fill, right);
    buf[sign + left + body_bytes + right] = '\0';
    return buf;
}

char* multigen_pyformat_int(long long v, char fill, char align, int width, char type, char* buf, size_t cap) {
    // Negate in unsigned arithmetic so LLONG_MIN has a magnitude.
    unsigned long long mag = v < 0 ? 0ULL - (unsigned long long)v : (unsigned long long)v;
    if (cap < 72) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Formatted value exceeds its buffer");
        buf[0] = '\0';
        return buf;
    }
    size_t n = 0;
    if (type == 'b') {
        do {
            buf[n++] = (char)('0' + (mag & 1));
            mag >>= 1;
        } while (mag);
        for (size_t i = 0; i < n / 2; i++) {
            char t = buf[i];
            buf[i] = buf[n - 1 - i];
            buf[n - 1 - i] = t;
        }
    } else {
        const char* fmt = type == 'x' ? "%llx" : type == 'X' ? "%llX" : type == 'o' ? "%llo" : "%llu";
        n = (size_t)snprintf(buf, cap, fmt, mag);
    }
    return format_pad(v < 0, buf, n, fill, align, width, cap);
}

char* multigen_pyformat_float(double v, char fill, char align, int width, int precision, char type, char* buf,
                            size_t cap) {
    // Format the magnitude, then add the sign while padding. signbit keeps -0.0 negative, as Python does.
    double mag = fabs(v);
    int p = precision < 0 ? 6 : precision;
    int n;
    if (type == 0) {
        n = cap >= 32 ? (int)strlen(multigen_float_repr(mag, buf)) : -1;
    } else if (type == '%') {
        n = snprintf(buf, cap, "%.*f", p, mag * 100.0);
        if (n >= 0 && (size_t)n + 1 < cap) buf[n++] = '%', buf[n] = '\0';
        else n = -1;
    } else {
        n = snprintf(buf, cap, type == 'e' ? "%.*e" : type == 'E' ? "%.*E" : "%.*f", p, mag);
    }
    if (n < 0 || (size_t)n >= cap) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Formatted value exceeds its buffer");
        buf[0] = '\0';
        return buf;
    }
    return format_pad(signbit(v) && !isnan(v), buf, (size_t)n, fill, align, width, cap);
}

char* multigen_pyformat_str(const char* s, char fill, char align, int width, int precision) {
    size_t n = strlen(s);
    if (precision >= 0) {
        // Truncate to precision code points.
        size_t seen = 0, i = 0;
        for (; i < n; i++) {
            if (((unsigned char)s[i] & 0xC0) != 0x80 && seen++ == (size_t)precision) break;
        }
        n = i;
    }
    size_t cap = n + (width > 0 ? (size_t)width : 0) + 1;
    char* buf = malloc(cap);
    if (!buf) {
        abort();
    }
    memcpy(buf, s, n);
    return format_pad(0, buf, n, fill, align, width, cap);
}

static char* format_alloc(size_t size) {
    char* text = malloc(size);
    if (!text) mgen_throw(MGEN_ERROR_MEMORY, "out of memory in a format");
    return text;
}

long long multigen_spec_size(long long size) {
    // Python reads a negative width as a sign and a width.
    if (size < 0 || size > INT_MAX) mgen_unsupported("a computed width or precision is negative or too large");
    return size;
}

static char* format_put(char* at, const char* text) {
    size_t size = strlen(text);
    memcpy(at, text, size + 1);
    return at + size;
}

// Join sign, prefix, digits and the rest, padded to the width. '=' pads after the prefix, and zeros there are grouped.
static char* format_join(const char* sign, const char* prefix, const char* digits, size_t count, const char* rest,
                         int every, multigen_spec_t f) {
    size_t around = strlen(sign) + strlen(prefix) + strlen(rest), room = f.width > 0 ? (size_t)f.width : 0;
    size_t size = 2 * (count + room) + 4;
    char* grouped = format_alloc(size);
    size_t at = size;
    grouped[--at] = '\0';
    if (count && f.group) {
        bool zeros = f.align == '=' && strcmp(f.fill, "0") == 0;
        long long least = zeros && room > around ? (long long)(room - around) : 0;  // Digits and separators needed.
        size_t left = count;
        for (;;) {
            for (int i = 0; i < every && (left || least > 0 || i == 0); i++, least--) {
                grouped[--at] = left ? digits[--left] : '0';
            }
            if (!left && least <= 0) break;
            grouped[--at] = f.group;
            least--;
        }
    } else {
        at -= count;
        memcpy(grouped + at, digits, count);
    }
    size_t shown = around + (size - 1 - at) - strlen(rest) + utf8_len(rest, strlen(rest));
    size_t pad = room > shown ? room - shown : 0;
    size_t left = f.align == '<' ? 0 : f.align == '^' ? pad / 2 : pad;
    char* text = format_alloc(around + (size - at) + pad * strlen(f.fill) + 1);
    char* p = text;
    if (f.align == '=') p = format_put(format_put(p, sign), prefix);
    for (size_t i = 0; i < left; i++) p = format_put(p, f.fill);
    if (f.align != '=') p = format_put(format_put(p, sign), prefix);
    p = format_put(format_put(p, grouped + at), rest);
    for (size_t i = left; i < pad; i++) p = format_put(p, f.fill);
    free(grouped);
    return text;
}

static const char* format_sign(bool negative, char sign) {
    return negative ? "-" : sign == '+' ? "+" : sign == ' ' ? " " : "";
}

char* multigen_spec_int(long long v, multigen_spec_t f) {
    char digits[72];
    unsigned long long left = v < 0 ? 0ULL - (unsigned long long)v : (unsigned long long)v;
    unsigned base = f.type == 'b' ? 2 : f.type == 'o' ? 8 : f.type == 'x' || f.type == 'X' ? 16 : 10;
    size_t at = sizeof digits;
    do {
        digits[--at] = (f.type == 'X' ? "0123456789ABCDEF" : "0123456789abcdef")[left % base];
    } while (left /= base);
    char prefix[3] = {'0', f.type, '\0'};
    return format_join(format_sign(v < 0, f.sign), f.prefix && base != 10 ? prefix : "", digits + at,
                       sizeof digits - at, "", base == 10 ? 3 : 4, f);
}

char* multigen_spec_float(double v, multigen_spec_t f) {
    double size = fabs(v);
    int precision = f.precision < 0 ? 6 : (int)f.precision;
    bool percent = f.type == '%', general = f.type == 0 && f.precision >= 0 && isfinite(v);
    size_t cap = (size_t)precision + 350;
    char* text = format_alloc(cap);
    if (percent) size *= 100.0;
    if (f.type == 0 && !general) {
        multigen_float_repr(size, text);
    } else if (general) {
        // As 'g', but a number without an exponent keeps ".0", and takes an exponent one digit sooner.
        if (precision == 0) precision = 1;
        snprintf(text, cap, "%.*e", precision - 1, size);
        int exponent = atoi(strchr(text, 'e') + 1);
        bool scientific = exponent < -4 || exponent + 1 > precision - 1;
        if (!scientific) snprintf(text, cap, "%.*f", precision - 1 - exponent, size);
        char* tail = scientific ? strchr(text, 'e') : text + strlen(text);
        char* end = tail;
        if (memchr(text, '.', (size_t)(tail - text))) {
            while (end[-1] == '0') end--;
            if (end[-1] == '.') end--;
        }
        memmove(end, tail, strlen(tail) + 1);
        if (!strpbrk(text, ".e")) strcat(text, ".0");
    } else {
        char form[] = {'%', '.', '*', percent ? 'f' : f.type, '\0'};
        snprintf(text, cap, form, precision, size);
    }
    if (percent) strcat(text, "%");
    size_t count = strspn(text, "0123456789");
    char* rest = format_alloc(strlen(text) + 1);
    strcpy(rest, text + count);
    char* made = format_join(format_sign(signbit(v) && !isnan(v), f.sign), "", text, count, rest, 3, f);
    free(text);
    free(rest);
    return made;
}

char* multigen_spec_str(const char* s, multigen_spec_t f) {
    char* shown = (multigen_pyformat_str)(s, ' ', '<', 0, (int)f.precision);
    char* made = format_join("", "", "", 0, shown, 3, f);
    free(shown);
    return made;
}

double multigen_round_float(double x, long long digits) {
    if (!isfinite(x) || x == 0.0 || digits > 323) return x;
    char text[700];
    if (digits >= 0) {
        snprintf(text, sizeof text, "%.*f", (int)digits, x);
    } else {
        snprintf(text, sizeof text, "%.17e", x);
        long long kept = atoi(strchr(text, 'e') + 1) + digits;  // Digits that stay after the first.
        if (kept < -1) return copysign(0.0, x);
        if (kept == -1) {  // It rounds to 0 or to one unit.
            char unit[32];
            snprintf(unit, sizeof unit, "5e%lld", -digits - 1);
            if (fabs(x) <= strtod(unit, NULL)) return copysign(0.0, x);
            snprintf(unit, sizeof unit, "1e%lld", -digits);
            return copysign(strtod(unit, NULL), x);
        }
        snprintf(text, sizeof text, "%.*e", (int)kept, x);
    }
    double made = strtod(text, NULL);
    if (isinf(made)) mgen_throw(MGEN_ERROR_VALUE, "rounded value too large to represent");
    return made;
}

long long multigen_round_int(long long x, long long digits) {
    if (digits >= 0) return x;
    if (digits < -19) return 0;
    __int128 unit = 1;
    while (digits++ < 0) unit *= 10;
    __int128 rest = x % unit, whole = x - rest, size = rest < 0 ? -rest : rest;
    if (size * 2 > unit || (size * 2 == unit && (whole / unit) % 2 != 0)) whole += x < 0 ? -unit : unit;
    if (whole > LLONG_MAX || whole < LLONG_MIN) mgen_overflow("int result of round() needs more than 64 bits");
    return (long long)whole;
}

long long multigen_pow_mod(long long base, long long exponent, long long modulus) {
    if (modulus == 0) mgen_raise(MGEN_ERROR_VALUE, "pow() 3rd argument cannot be 0");
    __int128 m = modulus < 0 ? -(__int128)modulus : modulus, b = base % m, result = 1 % m;
    if (b < 0) b += m;
    unsigned long long left = exponent < 0 ? 0ULL - (unsigned long long)exponent : (unsigned long long)exponent;
    if (exponent < 0) {  // Invert the base by Euclid's algorithm.
        __int128 r = m, next = b, t = 0, u = 1;
        while (next) {
            __int128 q = r / next, swap = r - q * next;
            r = next, next = swap;
            swap = t - q * u;
            t = u, u = swap;
        }
        if (r != 1) mgen_raise(MGEN_ERROR_VALUE, "base is not invertible for the given modulus");
        b = t < 0 ? t + m : t;
        b %= m;
    }
    for (; left; left >>= 1) {
        if (left & 1) result = result * b % m;
        b = b * b % m;
    }
    return (long long)(modulus < 0 && result ? result - m : result);
}

/**
 * Python bool() function implementations
 */
int multigen_bool(const void* obj, int (*is_truthy)(const void*)) {
    if (!obj || !is_truthy) return 0;
    return is_truthy(obj);
}

int multigen_bool_int(long long value) {
    return value != 0;
}

int multigen_bool_float(double value) {
    return value != 0.0 && !isnan(value);
}

int multigen_bool_cstring(const char* str) {
    return str != NULL && str[0] != '\0';
}

/**
 * Python abs() function implementations
 */
long long multigen_abs_int(long long value) {
    if (value == LLONG_MIN) {
        mgen_overflow("int result of abs() needs more than 64 bits");
    }
    return value < 0 ? -value : value;
}

double multigen_abs_float(double value) {
    return fabs(value);
}

/* A whole double as a 64-bit int. Python raises ValueError on NaN and OverflowError on infinity. */
static long long whole_double_to_int(double x) {
    if (isnan(x)) {
        mgen_raise(MGEN_ERROR_VALUE, "cannot convert float NaN to integer");
    }
    if (isinf(x)) {
        mgen_overflow("cannot convert float infinity to integer");
    }
    if (x < -9223372036854775808.0 || x >= 9223372036854775808.0) {
        mgen_overflow("int result of a float conversion needs more than 64 bits");
    }
    return (long long)x;
}

double multigen_pow_float(double base, double exp) {
    if (base == 0.0 && exp < 0.0 && isfinite(exp)) {
        mgen_throw(MGEN_ZERO_DIVISION_ERROR, "0.0 cannot be raised to a negative power");
    }
    if (base < 0.0 && isfinite(base) && isfinite(exp) && exp != floor(exp)) {
        mgen_unsupported("a negative float to a non-integer power is complex, which is not supported");
    }
    double result = pow(base, exp);
    if (isinf(result) && isfinite(base) && isfinite(exp)) {
        mgen_overflow("(34, 'Result too large')");
    }
    return result;
}

long long multigen_round(double x) {
    // The default rounding mode is round-half-to-even, as Python's round() is.
    return whole_double_to_int(nearbyint(x));
}

long long multigen_float_to_int(double x) {
    return whole_double_to_int(trunc(x));
}

long long multigen_ord_str(const char* s) {
    const unsigned char* p = (const unsigned char*)s;
    int length = p[0] < 0x80 ? 1 : (p[0] >> 5) == 0x6 ? 2 : (p[0] >> 4) == 0xE ? 3 : (p[0] >> 3) == 0x1E ? 4 : 0;
    long long code = length == 1 ? p[0] : p[0] & (0x7F >> length);
    for (int i = 1; i < length; i++) {
        if ((p[i] & 0xC0) != 0x80) {
            length = 0;
            break;
        }
        code = (code << 6) | (p[i] & 0x3F);
    }
    if (length == 0) {
        mgen_throw(MGEN_ERROR_VALUE, "ord() of invalid UTF-8");
    }
    if (p[0] == '\0' || p[length] != '\0') {
        mgen_throw(MGEN_ERROR_TYPE, "ord() expected a character");
    }
    return code;
}

long long multigen_slice_adjust(long long length, bool has_start, long long start, bool has_stop, long long stop,
                                long long step, long long* first) {
    // CPython's PySlice_Unpack and PySlice_AdjustIndices.
    if (step == 0) {
        mgen_raise(MGEN_ERROR_VALUE, "slice step cannot be zero");
    }
    if (step < -LLONG_MAX) {
        step = -LLONG_MAX;  // So that -step cannot overflow.
    }
    if (!has_start) {
        start = step < 0 ? LLONG_MAX : 0;
    }
    if (!has_stop) {
        stop = step < 0 ? LLONG_MIN : LLONG_MAX;
    }
    if (start < 0) {
        start = start + length < 0 ? (step < 0 ? -1 : 0) : start + length;
    } else if (start >= length) {
        start = step < 0 ? length - 1 : length;
    }
    if (stop < 0) {
        stop = stop + length < 0 ? (step < 0 ? -1 : 0) : stop + length;
    } else if (stop >= length) {
        stop = step < 0 ? length - 1 : length;
    }
    *first = start;
    if (step < 0) {
        return stop < start ? (start - stop - 1) / -step + 1 : 0;
    }
    return start < stop ? (stop - start - 1) / step + 1 : 0;
}

char* multigen_chr(long long code) {
    if (code < 0 || code > 0x10FFFF) {
        mgen_throw(MGEN_ERROR_VALUE, "chr() arg not in range(0x110000)");
    }
    if (code >= 0xD800 && code <= 0xDFFF) {
        mgen_unsupported("chr() of a surrogate has no UTF-8 encoding");
    }
    char* out = malloc(5);
    if (!out) {
        abort();
    }
    unsigned char* p = (unsigned char*)out;
    if (code == 0) mgen_nul_seen = true;
    if (code < 0x80 && code > 0) {
        *p++ = (unsigned char)code;
    } else if (code < 0x800) {
        *p++ = (unsigned char)(0xC0 | (code >> 6));
        *p++ = (unsigned char)(0x80 | (code & 0x3F));
    } else if (code < 0x10000) {
        *p++ = (unsigned char)(0xE0 | (code >> 12));
        *p++ = (unsigned char)(0x80 | ((code >> 6) & 0x3F));
        *p++ = (unsigned char)(0x80 | (code & 0x3F));
    } else {
        *p++ = (unsigned char)(0xF0 | (code >> 18));
        *p++ = (unsigned char)(0x80 | ((code >> 12) & 0x3F));
        *p++ = (unsigned char)(0x80 | ((code >> 6) & 0x3F));
        *p++ = (unsigned char)(0x80 | (code & 0x3F));
    }
    *p = '\0';
    return out;
}

int multigen_qsort_cmp_int(const void* a, const void* b) {
    long long x = *(const long long*)a, y = *(const long long*)b;
    return (x > y) - (x < y);
}

int multigen_qsort_cmp_bool(const void* a, const void* b) {
    return *(const bool*)a - *(const bool*)b;
}

int multigen_qsort_cmp_double(const void* a, const void* b) {
    double x = *(const double*)a, y = *(const double*)b;
    return (x > y) - (x < y);
}

void multigen_missing_int(long long key) {
    char message[24];
    snprintf(message, sizeof(message), "%lld", key);
    mgen_raise(MGEN_KEY_ERROR, message);
}

void multigen_missing_float(double key) {
    char message[32];
    mgen_raise(MGEN_KEY_ERROR, multigen_float_repr(key, message));
}

void multigen_missing_str(const char* key) {
    multigen_sb_t sb = {0};
    multigen_sb_str_repr(&sb, key);
    mgen_temps_add(multigen_sb_finish(&sb), NULL);
    mgen_raise(MGEN_KEY_ERROR, mgen_temps.items[mgen_temps.count - 1].memory);
}

long long multigen_cut(void* data, long long length, size_t width, bool has_start, long long start, bool has_stop,
                       long long stop, long long step) {
    long long first;
    long long count = multigen_slice_adjust(length, has_start, start, has_stop, stop, step, &first);
    if (count == 0) return 0;
    if (step < 0) {
        first += (count - 1) * step;
        step = -step;
    }
    char* base = data;
    char* cut = malloc((size_t)count * width);
    if (!cut) abort();
    char* to = base + (size_t)first * width;
    for (long long k = 0; k < count; k++) {
        char* from = base + (size_t)(first + k * step) * width;
        memcpy(cut + (size_t)k * width, from, width);
        long long kept = k + 1 < count ? step - 1 : length - (first + k * step) - 1;
        memmove(to, from + width, (size_t)kept * width);
        to += (size_t)kept * width;
    }
    memcpy(to, cut, (size_t)count * width);
    free(cut);
    return count;
}

long long multigen_splice(void* data, long long length, size_t width, long long first, long long count, long long step,
                          const void* added, long long added_count) {
    char* base = data;
    if (step == 1) {
        char* at = base + (size_t)first * width;
        size_t after = (size_t)(length - first - count) * width;
        if (after) memmove(at + (size_t)added_count * width, at + (size_t)count * width, after);
        if (added_count) memcpy(at, added, (size_t)added_count * width);
        return added_count - count;
    }
    for (long long k = 0; k < count; k++) {
        memcpy(base + (size_t)(first + k * step) * width, (const char*)added + (size_t)k * width, width);
    }
    return 0;
}

void multigen_check_splice(long long step, long long count, long long added) {
    if (step == 1 || count == added) return;
    char message[120];
    snprintf(message, sizeof(message), "attempt to assign sequence of size %lld to extended slice of size %lld", added,
             count);
    mgen_raise(MGEN_ERROR_VALUE, message);
}

void multigen_check_several(size_t count, const char* function, const char* type) {
    if (count > 1) return;
    char message[120];
    if (count == 0) {
        snprintf(message, sizeof(message), "%s expected at least 1 argument, got 0", function);
    } else if (type) {
        snprintf(message, sizeof(message), "'%s' object is not iterable", type);
    } else {
        mgen_unsupported("min(*xs) or max(*xs) of one value, which Python reads as an iterable");
    }
    mgen_raise(MGEN_ERROR_TYPE, message);
}

void multigen_missing_text(const char* repr) {
    mgen_raise(MGEN_KEY_ERROR, repr);
}

void multigen_stable_sort(void* base, size_t count, size_t size, int (*compare)(const void*, const void*),
                          bool reverse) {
    if (count < 2) return;
    char* from = base;
    char* spare = malloc(count * size);
    if (!spare) abort();
    char* to = spare;
    for (size_t width = 1; width < count; width *= 2) {
        for (size_t start = 0; start < count; start += 2 * width) {
            size_t left = start, middle = start + width < count ? start + width : count;
            size_t right = middle, end = middle + width < count ? middle + width : count;
            for (size_t out = start; out < end; out++) {
                bool take_left = right == end;
                if (left < middle && right < end) {
                    int order = compare(from + left * size, from + right * size);
                    take_left = reverse ? order >= 0 : order <= 0;
                }
                memcpy(to + out * size, from + (take_left ? left++ : right++) * size, size);
            }
        }
        char* sorted = to;
        to = from;
        from = sorted;
    }
    if (from != base) memcpy(base, from, count * size);
    free(spare);
}

void multigen_check_order(const void* base, size_t count, size_t size, int (*compare)(const void*, const void*)) {
    for (size_t i = 1; i < count; i++) {
        const char* at = (const char*)base + i * size;
        if (compare(at - size, at) == 0) {
            mgen_unsupported("sorted() of a set: __lt__() leaves two elements unordered, and CPython's set order is "
                             "not reproduced");
        }
    }
}

void multigen_sort_by_key(void* base, size_t count, size_t size, const void* keys, size_t key_size,
                          int (*compare)(const void*, const void*), bool reverse) {
    if (count < 2) return;
    // Each record is a key, then its element, both padded to 8 bytes.
    size_t at = (key_size + 7) / 8 * 8, stride = at + (size + 7) / 8 * 8;
    char* records = malloc(count * stride);
    if (!records) abort();
    for (size_t i = 0; i < count; i++) {
        memcpy(records + i * stride, (const char*)keys + i * key_size, key_size);
        memcpy(records + i * stride + at, (char*)base + i * size, size);
    }
    multigen_stable_sort(records, count, stride, compare, reverse);
    for (size_t i = 0; i < count; i++) memcpy((char*)base + i * size, records + i * stride + at, size);
    free(records);
}

multigen_key_column_t multigen_key_columns[MULTIGEN_KEY_COLUMNS];
size_t multigen_key_column_count;

int multigen_compare_rows(const void* a, const void* b) {
    size_t left = (size_t)*(const long long*)a, right = (size_t)*(const long long*)b;
    for (size_t i = 0; i < multigen_key_column_count; i++) {
        const multigen_key_column_t* column = &multigen_key_columns[i];
        const char* data = column->data;
        int order = column->compare(data + left * column->size, data + right * column->size);
        if (order != 0) return order;
    }
    return 0;
}

size_t multigen_best_key(const void* keys, size_t count, size_t size, int (*compare)(const void*, const void*),
                         bool largest) {
    const char* key = keys;
    size_t best = 0;
    for (size_t i = 1; i < count; i++) {
        int order = compare(key + i * size, key + best * size);
        if (largest ? order > 0 : order < 0) best = i;
    }
    return best;
}

/**
 * Python min() and max() implementations
 */
long long multigen_min_int_array(const long long* arr, size_t size) {
    if (!arr || size == 0) {
        multigen_raise_exception(MGEN_ERROR_VALUE, "min() arg is an empty sequence");
        return 0;
    }

    long long min_val = arr[0];
    for (size_t i = 1; i < size; i++) {
        if (arr[i] < min_val) {
            min_val = arr[i];
        }
    }
    return min_val;
}

long long multigen_max_int_array(const long long* arr, size_t size) {
    if (!arr || size == 0) {
        multigen_raise_exception(MGEN_ERROR_VALUE, "max() arg is an empty sequence");
        return 0;
    }

    long long max_val = arr[0];
    for (size_t i = 1; i < size; i++) {
        if (arr[i] > max_val) {
            max_val = arr[i];
        }
    }
    return max_val;
}

double multigen_min_float_array(const double* arr, size_t size) {
    if (!arr || size == 0) {
        multigen_raise_exception(MGEN_ERROR_VALUE, "min() arg is an empty sequence");
        return 0.0;
    }

    double min_val = arr[0];
    for (size_t i = 1; i < size; i++) {
        if (arr[i] < min_val || isnan(min_val)) {
            min_val = arr[i];
        }
    }
    return min_val;
}

double multigen_max_float_array(const double* arr, size_t size) {
    if (!arr || size == 0) {
        multigen_raise_exception(MGEN_ERROR_VALUE, "max() arg is an empty sequence");
        return 0.0;
    }

    double max_val = arr[0];
    for (size_t i = 1; i < size; i++) {
        if (arr[i] > max_val || isnan(max_val)) {
            max_val = arr[i];
        }
    }
    return max_val;
}

/**
 * Python sum() implementations
 */
long long multigen_sum_int_array(const long long* arr, size_t size) {
    if (!arr) return 0;

    long long sum = 0;
    for (size_t i = 0; i < size; i++) {
        // Check for overflow
        sum = multigen_add_int(sum, arr[i]);
    }
    return sum;
}

/* CPython 3.12+ sums floats with Neumaier compensation: sum([0.1] * 10) is 1.0, not 0.9999999999999999. */
double multigen_sum_float_array(const double* arr, size_t size) {
    if (size == 0) {
        mgen_unsupported("sum() of an empty list[float] is the int 0, which this float expression cannot hold");
    }
    double sum = 0.0, c = 0.0;
    for (size_t i = 0; i < size; i++) {
        double t = sum + arr[i];
        c += fabs(sum) >= fabs(arr[i]) ? (sum - t) + arr[i] : (arr[i] - t) + sum;
        sum = t;
    }
    /* As CPython: keep the sign of a negative result, and an infinite sum from turning NaN. */
    if (c != 0.0 && isfinite(c)) {
        sum += c;
    }
    return sum;
}

/**
 * Python range() implementations
 */
multigen_range_t multigen_range(long long stop) {
    return multigen_range_full(0, stop, 1);
}

multigen_range_t multigen_range_start_stop(long long start, long long stop) {
    return multigen_range_full(start, stop, 1);
}

multigen_range_t multigen_range_full(long long start, long long stop, long long step) {
    multigen_range_t range;
    range.start = start;
    range.stop = stop;
    range.step = step;
    range.current = start;

    if (step == 0) {
        multigen_raise_exception(MGEN_ERROR_VALUE, "range() arg 3 must not be zero");
    }

    return range;
}

long long multigen_range_next(multigen_range_t* range) {
    if (!range || !multigen_range_has_next(range)) {
        return 0;
    }

    long long current = range->current;
    range->current += range->step;
    return current;
}

int multigen_range_has_next(const multigen_range_t* range) {
    if (!range) return 0;

    if (range->step > 0) {
        return range->current < range->stop;
    } else {
        return range->current > range->stop;
    }
}

/**
 * Character classification functions
 */
int multigen_isalpha_char(char c) {
    return isalpha((unsigned char)c);
}

int multigen_isdigit_char(char c) {
    return isdigit((unsigned char)c);
}

int multigen_isspace_char(char c) {
    return isspace((unsigned char)c);
}

int multigen_isalnum_char(char c) {
    return isalnum((unsigned char)c);
}

/**
 * Character case conversion
 */
char multigen_lower_char(char c) {
    return (char)tolower((unsigned char)c);
}

char multigen_upper_char(char c) {
    return (char)toupper((unsigned char)c);
}

/**
 * Python ord() of one byte
 */
int multigen_ord(char c) {
    return (int)(unsigned char)c;
}

/**
 * Comparison functions
 */
int multigen_cmp_int(long long a, long long b) {
    if (a < b) return -1;
    if (a > b) return 1;
    return 0;
}

int multigen_cmp_float(double a, double b) {
    if (isnan(a) || isnan(b)) {
        return isnan(a) ? (isnan(b) ? 0 : -1) : 1;
    }
    if (a < b) return -1;
    if (a > b) return 1;
    return 0;
}

int multigen_cmp_string(const char* a, const char* b) {
    if (!a && !b) return 0;
    if (!a) return -1;
    if (!b) return 1;
    return mgen_str_order(a, b);
}

/**
 * Python slice implementations
 */
multigen_python_slice_t multigen_slice_new(void) {
    multigen_python_slice_t slice = {0, 0, 1, 0, 0, 0};
    return slice;
}

multigen_python_slice_t multigen_slice_start_stop(int start, int stop) {
    multigen_python_slice_t slice = {start, stop, 1, 1, 1, 0};
    return slice;
}

multigen_python_slice_t multigen_slice_full(int start, int stop, int step) {
    multigen_python_slice_t slice = {start, stop, step, 1, 1, 1};
    return slice;
}

multigen_error_t multigen_normalize_python_slice(const multigen_python_slice_t* slice,
                                        size_t seq_len,
                                        multigen_normalized_slice_t* result) {
    if (!slice || !result) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Invalid slice parameters");
        return MGEN_ERROR_VALUE;
    }

    if (slice->has_step && slice->step == 0) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Slice step cannot be zero");
        return MGEN_ERROR_VALUE;
    }

    int step = slice->has_step ? slice->step : 1;
    result->step = (size_t)abs(step);

    // Normalize start
    int start = slice->has_start ? slice->start : (step > 0 ? 0 : (int)seq_len - 1);
    if (start < 0) start += (int)seq_len;
    if (start < 0) start = (step > 0) ? 0 : -1;
    if (start >= (int)seq_len) start = (step > 0) ? (int)seq_len : (int)seq_len - 1;
    result->start = (size_t)start;

    // Normalize stop
    int stop = slice->has_stop ? slice->stop : (step > 0 ? (int)seq_len : -1);
    if (stop < 0) stop += (int)seq_len;
    if (stop < 0) stop = (step > 0) ? 0 : -1;
    if (stop >= (int)seq_len) stop = (step > 0) ? (int)seq_len : (int)seq_len - 1;
    result->stop = (size_t)stop;

    // Calculate length
    if (step > 0) {
        result->length = (result->start < result->stop) ?
                        (result->stop - result->start + result->step - 1) / result->step : 0;
    } else {
        result->length = (result->start > result->stop) ?
                        (result->start - result->stop + result->step - 1) / result->step : 0;
    }

    return MGEN_OK;
}

/**
 * Exception handling
 */
void multigen_raise_exception(multigen_error_t type, const char* message) {
    multigen_current_exception.type = type;
    if (message) {
        strncpy(multigen_current_exception.message, message,
                sizeof(multigen_current_exception.message) - 1);
        multigen_current_exception.message[sizeof(multigen_current_exception.message) - 1] = '\0';
    } else {
        multigen_current_exception.message[0] = '\0';
    }
    // Simple traceback - could be enhanced
    snprintf(multigen_current_exception.traceback, sizeof(multigen_current_exception.traceback),
             "Traceback: %s", multigen_error_name(type));
}

void multigen_clear_exception(void) {
    multigen_current_exception.type = MGEN_OK;
    multigen_current_exception.message[0] = '\0';
    multigen_current_exception.traceback[0] = '\0';
}

int multigen_has_exception(void) {
    return multigen_current_exception.type != MGEN_OK;
}

const multigen_exception_t* multigen_get_exception(void) {
    return &multigen_current_exception;
}

/**
 * Truthiness testing
 */
int multigen_is_truthy_int(int value) {
    return value != 0;
}

int multigen_is_truthy_float(double value) {
    return value != 0.0 && !isnan(value);
}

int multigen_is_truthy_cstring(const char* str) {
    return str != NULL && str[0] != '\0';
}

int multigen_is_truthy_pointer(const void* ptr) {
    return ptr != NULL;
}

/**
 * Type system
 */
const char* multigen_type_name(multigen_python_type_t type) {
    switch (type) {
        case MGEN_TYPE_NONE: return "NoneType";
        case MGEN_TYPE_BOOL: return "bool";
        case MGEN_TYPE_INT: return "int";
        case MGEN_TYPE_FLOAT: return "float";
        case MGEN_TYPE_STRING: return "str";
        case MGEN_TYPE_LIST: return "list";
        case MGEN_TYPE_DICT: return "dict";
        case MGEN_TYPE_SET: return "set";
        case MGEN_TYPE_TUPLE: return "tuple";
        default: return "unknown";
    }
}

/**
 * Simple format string operations
 */
char* multigen_format_simple(const char* template_str, const char* arg) {
    if (!template_str || !arg) {
        multigen_raise_exception(MGEN_ERROR_VALUE, "Invalid format parameters");
        return NULL;
    }

    // Find {} in template and replace with arg
    const char* placeholder = strstr(template_str, "{}");
    if (!placeholder) {
        // No placeholder, just return copy of template
        size_t len = strlen(template_str);
        char* result = malloc(len + 1);
        if (!result) {
            multigen_raise_exception(MGEN_ERROR_MEMORY, "Failed to allocate format result");
            return NULL;
        }
        strcpy(result, template_str);
        return result;
    }

    size_t prefix_len = placeholder - template_str;
    size_t suffix_len = strlen(placeholder + 2); // Skip "{}"
    size_t arg_len = strlen(arg);
    size_t total_len = prefix_len + arg_len + suffix_len;

    char* result = malloc(total_len + 1);
    if (!result) {
        multigen_raise_exception(MGEN_ERROR_MEMORY, "Failed to allocate format result");
        return NULL;
    }

    memcpy(result, template_str, prefix_len);
    memcpy(result + prefix_len, arg, arg_len);
    strcpy(result + prefix_len + arg_len, placeholder + 2);

    return result;
}

char* multigen_format_int(const char* template_str, int value) {
    char buffer[32];
    snprintf(buffer, sizeof(buffer), "%d", value);
    return multigen_format_simple(template_str, buffer);
}

char* multigen_format_float(const char* template_str, double value) {
    char buffer[64];
    snprintf(buffer, sizeof(buffer), "%g", value);
    return multigen_format_simple(template_str, buffer);
}

/**
 * Python zip() implementation
 */
multigen_zip_iterator_t multigen_zip_arrays(void* arr1, size_t size1, size_t elem_size1,
                                   void* arr2, size_t size2, size_t elem_size2) {
    multigen_zip_iterator_t iter;
    iter.first = arr1;
    iter.second = arr2;
    iter.index = 0;
    iter.size1 = size1;
    iter.size2 = size2;
    iter.element_size1 = elem_size1;
    iter.element_size2 = elem_size2;
    return iter;
}

int multigen_zip_next(multigen_zip_iterator_t* iter, void** elem1, void** elem2) {
    if (!iter || !elem1 || !elem2) return 0;

    if (iter->index >= iter->size1 || iter->index >= iter->size2) {
        return 0; // End of iteration
    }

    *elem1 = (char*)iter->first + iter->index * iter->element_size1;
    *elem2 = (char*)iter->second + iter->index * iter->element_size2;
    iter->index++;

    return 1;
}

/**
 * Python enumerate() implementation
 */
void multigen_enumerate_array(void* array, size_t size, size_t element_size,
                         multigen_python_enumerate_callback_t callback, void* userdata) {
    if (!array || !callback) {
        multigen_raise_exception(MGEN_ERROR_VALUE, "Invalid enumerate parameters");
        return;
    }

    for (size_t i = 0; i < size; i++) {
        multigen_enumerate_item_t item;
        item.index = i;
        item.element = (char*)array + i * element_size;
        callback(&item, userdata);
    }
}

/**
 * Python print() function implementations
 */
void print_int(int value) {
    printf("%d\n", value);
}

void print_float(double value) {
    printf("%g\n", value);
}

void print_string(const char* str) {
    printf("%s\n", str ? str : "");
}

static bool names_include(const char* names, const char* name) {
    size_t length = strlen(name);
    for (const char* at = names; length && *at; at += *at == ',') {
        size_t size = strcspn(at, ",");
        if (size == length && memcmp(at, name, size) == 0) return true;
        at += size;
    }
    return false;
}

bool multigen_check_keyword(const char* key, const char* function, const char* taken, const char* allowed) {
    char message[256];
    if (names_include(taken, key)) {
        snprintf(message, sizeof message, "%s() got multiple values for argument '%s'", function, key);
        mgen_throw(MGEN_ERROR_TYPE, message);
    }
    if (*allowed && !names_include(allowed, key)) {
        snprintf(message, sizeof message, "%s() got an unexpected keyword argument '%s'", function, key);
        mgen_throw(MGEN_ERROR_TYPE, message);
    }
    return true;
}

bool multigen_check_absent(bool given, const char* name, const char* function) {
    if (given) {
        char message[256];
        snprintf(message, sizeof message, "the dict after `**` gives '%s' of %s() a value of another type", name, function);
        mgen_unsupported(message);
    }
    return true;
}

bool multigen_check_given(bool given, const char* name, const char* function) {
    if (!given) {
        char message[256];
        snprintf(message, sizeof message, "%s() missing a required argument: '%s'", function, name);
        mgen_throw(MGEN_ERROR_TYPE, message);
    }
    return true;
}

void multigen_check_arguments(long long size, long long wanted, bool more, const char* function) {
    if (size == wanted || (more && size > wanted)) return;
    char message[256];
    snprintf(message, sizeof message, "%s() takes %lld arguments after `*` but %lld were given", function, wanted, size);
    mgen_throw(MGEN_ERROR_TYPE, message);
}

void multigen_check_unpack(long long size, long long wanted, bool starred) {
    char message[96];
    if (size < wanted) {
        snprintf(message, sizeof message, "not enough values to unpack (expected %s%lld, got %lld)",
                 starred ? "at least " : "", wanted, size);
        mgen_raise(MGEN_ERROR_VALUE, message);
    }
    if (size > wanted && !starred) {
        // Python 3.14 adds the number it got.
        snprintf(message, sizeof message, "too many values to unpack (expected %lld)", wanted);
        mgen_throw(MGEN_ERROR_VALUE, message);
    }
}
