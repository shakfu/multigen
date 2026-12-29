/**
 * MultiGen Runtime Library - File I/O Operations Implementation
 */

#define _POSIX_C_SOURCE 200809L

#include "multigen_file_ops.h"
#include "multigen_string_ops.h"
#include <stdbool.h>
#include <unistd.h>

// Platform-specific includes for path operations
#ifdef _WIN32
    #include <windows.h>
    #define PATH_SEPARATOR "\\"
#else
    #include <libgen.h>
    #define PATH_SEPARATOR "/"
#endif

multigen_file_t* multigen_open(const char* filename, const char* mode) {
    if (!filename || !mode) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Filename or mode is NULL");
        return NULL;
    }

    multigen_file_t* file = malloc(sizeof(multigen_file_t));
    if (!file) {
        MGEN_SET_ERROR(MGEN_ERROR_MEMORY, "Failed to allocate file handle");
        return NULL;
    }

    file->file = fopen(filename, mode);
    if (!file->file) {
        multigen_error_t error = multigen_errno_to_error(errno);
        MGEN_SET_ERROR_FMT(error, "Failed to open file '%s': %s", filename, strerror(errno));
        free(file);
        return NULL;
    }

    file->filename = multigen_strdup(filename);
    file->mode = multigen_strdup(mode);
    file->is_open = 1;

    if (!file->filename || !file->mode) {
        fclose(file->file);
        free(file->filename);
        free(file->mode);
        free(file);
        return NULL;
    }

    return file;
}

multigen_error_t multigen_close(multigen_file_t* file) {
    if (!file) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "File handle is NULL");
        return MGEN_ERROR_VALUE;
    }

    if (file->is_open && file->file) {
        if (fclose(file->file) != 0) {
            multigen_error_t error = multigen_errno_to_error(errno);
            MGEN_SET_ERROR_FMT(error, "Failed to close file '%s': %s",
                               file->filename, strerror(errno));
            return error;
        }
        file->is_open = 0;
    }

    free(file->filename);
    free(file->mode);
    free(file);

    return MGEN_OK;
}

char* multigen_read(multigen_file_t* file, size_t size) {
    if (!file || !file->is_open) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Invalid or closed file handle");
        return NULL;
    }

    if (size == 0) {
        // Read entire file
        fseek(file->file, 0, SEEK_END);
        long file_size = ftell(file->file);
        if (file_size < 0) {
            MGEN_SET_ERROR(MGEN_ERROR_IO, "Failed to get file size");
            return NULL;
        }
        fseek(file->file, 0, SEEK_SET);
        size = (size_t)file_size;
    }

    char* buffer = malloc(size + 1);
    if (!buffer) {
        MGEN_SET_ERROR(MGEN_ERROR_MEMORY, "Failed to allocate read buffer");
        return NULL;
    }

    size_t bytes_read = fread(buffer, 1, size, file->file);
    if (ferror(file->file)) {
        MGEN_SET_ERROR(MGEN_ERROR_IO, "Error reading from file");
        free(buffer);
        return NULL;
    }

    buffer[bytes_read] = '\0';
    return buffer;
}

char* multigen_readline(multigen_file_t* file) {
    if (!file || !file->is_open) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Invalid or closed file handle");
        return NULL;
    }

    size_t capacity = 128;
    char* line = malloc(capacity);
    if (!line) {
        MGEN_SET_ERROR(MGEN_ERROR_MEMORY, "Failed to allocate line buffer");
        return NULL;
    }

    size_t length = 0;
    int c;

    while ((c = fgetc(file->file)) != EOF) {
        if (length >= capacity - 1) {
            capacity *= 2;
            char* new_line = realloc(line, capacity);
            if (!new_line) {
                MGEN_SET_ERROR(MGEN_ERROR_MEMORY, "Failed to resize line buffer");
                free(line);
                return NULL;
            }
            line = new_line;
        }

        line[length++] = (char)c;
        if (c == '\n') break;
    }

    if (length == 0 && c == EOF) {
        free(line);
        return NULL; // End of file
    }

    line[length] = '\0';
    return line;
}

multigen_string_array_t* multigen_readlines(multigen_file_t* file) {
    if (!file || !file->is_open) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Invalid or closed file handle");
        return NULL;
    }

    multigen_string_array_t* lines = multigen_string_array_new();
    if (!lines) return NULL;

    char* line;
    while ((line = multigen_readline(file)) != NULL) {
        if (multigen_string_array_add(lines, line) != MGEN_OK) {
            free(line);
            multigen_string_array_free(lines);
            return NULL;
        }
    }

    return lines;
}

int multigen_write(multigen_file_t* file, const char* data) {
    if (!file || !file->is_open) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Invalid or closed file handle");
        return -1;
    }

    if (!data) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Data is NULL");
        return -1;
    }

    size_t len = strlen(data);
    size_t written = fwrite(data, 1, len, file->file);

    if (written < len) {
        MGEN_SET_ERROR(MGEN_ERROR_IO, "Failed to write complete data to file");
        return -1;
    }

    return (int)written;
}

multigen_error_t multigen_writelines(multigen_file_t* file, multigen_string_array_t* lines) {
    if (!file || !file->is_open) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Invalid or closed file handle");
        return MGEN_ERROR_VALUE;
    }

    if (!lines) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Lines array is NULL");
        return MGEN_ERROR_VALUE;
    }

    for (size_t i = 0; i < lines->count; i++) {
        if (lines->strings[i]) {
            if (multigen_write(file, lines->strings[i]) < 0) {
                return multigen_get_last_error();
            }
        }
    }

    return MGEN_OK;
}

int multigen_exists(const char* path) {
    if (!path) return 0;

    struct stat st;
    return stat(path, &st) == 0;
}

int multigen_isfile(const char* path) {
    if (!path) return 0;

    struct stat st;
    if (stat(path, &st) != 0) return 0;
    return S_ISREG(st.st_mode);
}

int multigen_isdir(const char* path) {
    if (!path) return 0;

    struct stat st;
    if (stat(path, &st) != 0) return 0;
    return S_ISDIR(st.st_mode);
}

long multigen_getsize(const char* path) {
    if (!path) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Path is NULL");
        return -1;
    }

    struct stat st;
    if (stat(path, &st) != 0) {
        multigen_error_t error = multigen_errno_to_error(errno);
        MGEN_SET_ERROR_FMT(error, "Failed to get file size for '%s': %s", path, strerror(errno));
        return -1;
    }

    return (long)st.st_size;
}

char* multigen_basename(const char* path) {
    if (!path) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Path is NULL");
        return NULL;
    }

    // Find the last occurrence of path separator
    const char* last_sep = strrchr(path, '/');
#ifdef _WIN32
    const char* last_sep_win = strrchr(path, '\\');
    if (last_sep_win > last_sep) last_sep = last_sep_win;
#endif

    const char* basename = last_sep ? last_sep + 1 : path;
    return multigen_strdup(basename);
}

char* multigen_dirname(const char* path) {
    if (!path) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Path is NULL");
        return NULL;
    }

    // Find the last occurrence of path separator
    const char* last_sep = strrchr(path, '/');
#ifdef _WIN32
    const char* last_sep_win = strrchr(path, '\\');
    if (last_sep_win > last_sep) last_sep = last_sep_win;
#endif

    if (!last_sep) {
        return multigen_strdup(".");
    }

    if (last_sep == path) {
        return multigen_strdup(PATH_SEPARATOR);
    }

    size_t dir_len = last_sep - path;
    char* dirname = malloc(dir_len + 1);
    if (!dirname) {
        MGEN_SET_ERROR(MGEN_ERROR_MEMORY, "Failed to allocate memory for dirname");
        return NULL;
    }

    memcpy(dirname, path, dir_len);
    dirname[dir_len] = '\0';

    return dirname;
}

char* multigen_path_join(const char* path1, const char* path2) {
    if (!path1 || !path2) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Path component is NULL");
        return NULL;
    }

    size_t len1 = strlen(path1);
    size_t len2 = strlen(path2);
    int need_separator = (len1 > 0 && path1[len1-1] != '/' && path1[len1-1] != '\\');

    size_t total_len = len1 + len2 + (need_separator ? 1 : 0);
    char* result = malloc(total_len + 1);
    if (!result) {
        MGEN_SET_ERROR(MGEN_ERROR_MEMORY, "Failed to allocate memory for path join");
        return NULL;
    }

    strcpy(result, path1);
    if (need_separator) {
        strcat(result, PATH_SEPARATOR);
    }
    strcat(result, path2);

    return result;
}

char* multigen_read_file(const char* filename) {
    multigen_file_t* file = multigen_open(filename, "r");
    if (!file) return NULL;

    char* content = multigen_read(file, 0);
    multigen_close(file);

    return content;
}

multigen_error_t multigen_write_file(const char* filename, const char* content) {
    multigen_file_t* file = multigen_open(filename, "w");
    if (!file) return multigen_get_last_error();

    if (multigen_write(file, content) < 0) {
        multigen_error_t error = multigen_get_last_error();
        multigen_close(file);
        return error;
    }

    return multigen_close(file);
}

multigen_error_t multigen_append_file(const char* filename, const char* content) {
    multigen_file_t* file = multigen_open(filename, "a");
    if (!file) return multigen_get_last_error();

    if (multigen_write(file, content) < 0) {
        multigen_error_t error = multigen_get_last_error();
        multigen_close(file);
        return error;
    }

    return multigen_close(file);
}

multigen_error_t multigen_with_file(const char* filename, const char* mode,
                           multigen_file_operation_t operation, void* userdata) {
    if (!operation) {
        MGEN_SET_ERROR(MGEN_ERROR_VALUE, "Operation function is NULL");
        return MGEN_ERROR_VALUE;
    }

    multigen_file_t* file = multigen_open(filename, mode);
    if (!file) return multigen_get_last_error();

    multigen_error_t result = operation(file, userdata);

    multigen_error_t close_result = multigen_close(file);
    return (result != MGEN_OK) ? result : close_result;
}

// Raise the OSError of errno, with Python's text; name is the file's, or NULL.
static void raise_io_error(const char* name) {
    int err = errno ? errno : EIO;
    multigen_sb_t sb = {0};
    char number[32];
    snprintf(number, sizeof number, "[Errno %d] ", err);
    multigen_sb_puts(&sb, number);
    multigen_sb_puts(&sb, strerror(err));
    if (name) {
        multigen_sb_puts(&sb, ": ");
        multigen_sb_str_repr(&sb, name);
    }
    char* text = multigen_sb_finish(&sb);
    mgen_temps_add(text, NULL);
    mgen_raise(multigen_errno_to_error(err), text);
}

// Python refuses a name with a NUL character. Its text varies between versions.
static void check_name(const char* name) {
    if (strstr(name, MGEN_NUL)) mgen_throw(MGEN_ERROR_VALUE, "embedded null byte");
}

FILE* multigen_file_open(const char* name, const char* mode) {
    check_name(name);
    FILE* f = fopen(name, mode);
    struct stat st;
    // fopen reads a directory without an error; Python's open() refuses it.
    if (f && fstat(fileno(f), &st) == 0 && S_ISDIR(st.st_mode)) {
        fclose(f);
        f = NULL;
        errno = EISDIR;
    }
    if (!f) raise_io_error(name);
    return f;
}

void multigen_file_remove(const char* name) {
    check_name(name);
    if (unlink(name) != 0) raise_io_error(name);
}

// Stop where a str cannot hold the text: C ends it at a NUL, and Python raises for bytes that are not UTF-8.
static void check_text(const char* text, size_t size) {
    const unsigned char* p = (const unsigned char*)text;
    const unsigned char* end = p + size;
    while (p < end) {
        if (*p < 0x80) {
            p++;
            continue;
        }
        int n = *p >= 0xC2 && *p <= 0xDF ? 2 : (*p >> 4) == 0xE ? 3 : *p >= 0xF0 && *p <= 0xF4 ? 4 : 0;
        bool valid = n != 0 && end - p >= n;
        for (int i = 1; valid && i < n; i++) valid = (p[i] & 0xC0) == 0x80;
        if (valid && n > 2) {  // Not an overlong form, a surrogate or a value above 0x10FFFF.
            valid = !((*p == 0xE0 && p[1] < 0xA0) || (*p == 0xED && p[1] > 0x9F) || (*p == 0xF0 && p[1] < 0x90) ||
                      (*p == 0xF4 && p[1] > 0x8F));
        }
        if (!valid) mgen_unsupported("the input is not valid UTF-8");
        p += n;
    }
}

long long multigen_file_write(FILE* f, const char* s) {
    if (mgen_nul_seen) multigen_text_write(f, s);
    else fputs(s, f);
    if (ferror(f)) raise_io_error(NULL);
    long long count = 0;
    for (const char* p = s; *p; p++) {
        if (((unsigned char)*p & 0xC0) != 0x80) count++;
    }
    return count;
}

// Replace each 0 byte of a buffer by the two bytes that stand for it in a str.
static char* with_nuls(char* buf, size_t n) {
    char* made = malloc(2 * n + 1);
    if (!made) mgen_throw(MGEN_ERROR_MEMORY, "Failed to grow read buffer");
    char* to = made;
    for (size_t i = 0; i < n; i++) {
        if (buf[i]) *to++ = buf[i];
        else memcpy(to, MGEN_NUL, 2), to += 2;
    }
    *to = '\0';
    free(buf);
    mgen_nul_seen = true;
    return made;
}

// Read to EOF, or through the first line ending when one_line is set.
static char* read_text(FILE* f, int one_line) {
    size_t cap = 256, n = 0;
    char* buf = malloc(cap);
    if (!buf) mgen_throw(MGEN_ERROR_MEMORY, "Failed to allocate read buffer");
    int c;
    bool plain = true;
    while ((c = getc_unlocked(f)) != EOF) {
        if (c == '\r' && f != stdin) {
            int next = getc_unlocked(f);
            if (next != '\n' && next != EOF) ungetc(next, f);
            c = '\n';
        }
        if (n + 1 >= cap) {
            char* grown = realloc(buf, cap *= 2);
            if (!grown) {
                free(buf);
                mgen_throw(MGEN_ERROR_MEMORY, "Failed to grow read buffer");
            }
            buf = grown;
        }
        plain &= c > 0 && c < 0x80;
        buf[n++] = (char)c;
        if (one_line && c == '\n') break;
    }
    if (ferror(f)) {
        free(buf);
        raise_io_error(NULL);
    }
    if (!plain) check_text(buf, n);
    buf[n] = '\0';
    return memchr(buf, 0, n) ? with_nuls(buf, n) : buf;
}

char* multigen_file_read(FILE* f) {
    return read_text(f, 0);
}

char* multigen_file_readline(FILE* f) {
    return read_text(f, 1);
}

void multigen_file_close(FILE* f) {
    // Python reports a failed final flush from close().
    if (fclose(f) != 0) raise_io_error(NULL);
}

char* multigen_input(const char* prompt) {
    multigen_text_write(stdout, prompt);
    fflush(stdout);
    char* line = read_text(stdin, 1);
    size_t size = strlen(line);
    if (size == 0) {
        free(line);
        mgen_raise(MGEN_ERROR_EOF, "EOF when reading a line");
    }
    if (line[size - 1] == '\n') line[size - 1] = '\0';
    return line;
}

int mgen_argument_count = 0;
char** mgen_argument_values = NULL;

void multigen_set_arguments(int count, char** values) {
    for (int i = 0; i < count; i++) check_text(values[i], strlen(values[i]));
    mgen_argument_count = count;
    mgen_argument_values = values;
}
