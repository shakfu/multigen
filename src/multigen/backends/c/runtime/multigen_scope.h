/**
 * MultiGen Runtime Library - Ownership in generated code
 *
 * Frees what a Python program would drop. Included by generated code only, after the headers it wraps.
 *
 * - A string the runtime allocates is a temporary: it joins `mgen_temps`, and each statement ends by
 *   releasing the temporaries it made.
 * - A str local or field owns its text: it takes over the newest temporary, or copies.
 * - MGEN_OWN registers a local in `mgen_owners`. Leaving its C scope drops it; so does a throw past it.
 */

#ifndef MGEN_SCOPE_H
#define MGEN_SCOPE_H

#include <stdlib.h>
#include <string.h>

#include "multigen_error_handling.h"
#include "multigen_file_ops.h"
#include "multigen_python_ops.h"
#include "multigen_string_ops.h"

/* A function's temporaries start at `mark`. `result` is the str it returns, handed to the caller's statement. */
typedef struct {
    size_t mark;
    char* result;
} mgen_scope_t;

/* Register a string as a temporary of the running statement. */
static inline char* mgen_temp_str(char* text) {
    if (text) mgen_temps_add(text, NULL);
    return text;
}

/* A temporary copy of text that a later operand may free. */
static inline char* mgen_str_copy(const char* text) {
    return mgen_temp_str(multigen_strdup(text));
}

/* Give the caller a string to keep: the newest temporary itself if text is one made since mark, else a copy. */
static inline char* mgen_str_own(const char* text, size_t mark) {
    if (!text) return NULL;
    if (mgen_temps.count > mark && mgen_temps.items[mgen_temps.count - 1].memory == text) {
        return mgen_temps.items[--mgen_temps.count].memory;
    }
    return multigen_strdup(text);
}

/* Assign to an owning slot. The new text is kept before the old is freed: it may be part of it. */
static inline void mgen_str_set(char* volatile* slot, const char* text, size_t mark) {
    char* old = *slot;
    *slot = mgen_str_own(text, mark);
    free(old);
}

static inline char* mgen_str_return(mgen_scope_t* scope, const char* text) {
    return scope->result = mgen_str_own(text, scope->mark);
}

/* Return an owning local without a copy. */
static inline char* mgen_str_move(mgen_scope_t* scope, char* volatile* slot) {
    scope->result = *slot;
    *slot = NULL;
    return scope->result;
}

static inline void mgen_scope_leave(mgen_scope_t* scope) {
    mgen_temps_release(scope->mark);
    mgen_temp_str(scope->result);
}

static inline void mgen_str_drop(void* slot) {
    free(*(char* volatile*)slot);
}

static inline void mgen_owner_leave(mgen_owner_t* owner) {
    mgen_owners = owner->outer;
    owner->drop(owner->object);
}

#define MGEN_SCOPE \
    __attribute__((cleanup(mgen_scope_leave))) mgen_scope_t __mgen_scope = {mgen_temps.count, NULL}

#define MGEN_OWN(name, drop_object) \
    __attribute__((cleanup(mgen_owner_leave))) mgen_owner_t __mgen_own_##name = { \
        (void*)&name, drop_object, mgen_owners}; \
    mgen_owners = &__mgen_own_##name

/* Room for a container that lives until its statement ends; drop frees what it holds. */
static inline void* mgen_temps_hold(size_t size, void (*drop)(void*)) {
    void* object = calloc(1, size);
    if (!object) abort();
    mgen_temps_add(object, drop);
    return object;
}

/* NAME##_drop_object frees the container whose address it is given: an STC value, or a pointer to a runtime map. */
#define MGEN_DROP_VALUE(T) \
    static inline void T##_drop_object(void* object) { T##_drop((T*)object); }
#define MGEN_DROP_MAP(T) \
    static inline void T##_drop_object(void* object) { T##_free(*(T##_t**)object); }
static inline void multigen_string_array_drop_object(void* object) {
    multigen_string_array_free(*(multigen_string_array_t**)object);
}

/* Orders list[str] elements: strcmp on UTF-8 gives Python's code point order. */
#define MGEN_DEFINE_COMPARE_CSTR \
    static inline int mgen_compare_cstr(const void* a, const void* b) { \
        return strcmp(cstr_str((const cstr*)a), cstr_str((const cstr*)b)); \
    }

/* Every runtime function that returns a new string. A macro does not expand inside its own expansion. */
#define multigen_chr(...) mgen_temp_str(multigen_chr(__VA_ARGS__))
#define multigen_file_read(...) mgen_temp_str(multigen_file_read(__VA_ARGS__))
#define multigen_file_readline(...) mgen_temp_str(multigen_file_readline(__VA_ARGS__))
#define multigen_int_to_string(...) mgen_temp_str(multigen_int_to_string(__VA_ARGS__))
#define multigen_pyformat_str(...) mgen_temp_str(multigen_pyformat_str(__VA_ARGS__))
#define multigen_sb_finish(...) mgen_temp_str(multigen_sb_finish(__VA_ARGS__))
#define multigen_sprintf_string(...) mgen_temp_str(multigen_sprintf_string(__VA_ARGS__))
#define multigen_str_char_at(...) mgen_temp_str(multigen_str_char_at(__VA_ARGS__))
#define multigen_str_concat(...) mgen_temp_str(multigen_str_concat(__VA_ARGS__))
#define multigen_str_index(...) mgen_temp_str(multigen_str_index(__VA_ARGS__))
#define multigen_str_join(...) mgen_temp_str(multigen_str_join(__VA_ARGS__))
#define multigen_str_lower(...) mgen_temp_str(multigen_str_lower(__VA_ARGS__))
#define multigen_str_lstrip(...) mgen_temp_str(multigen_str_lstrip(__VA_ARGS__))
#define multigen_str_lstrip_chars(...) mgen_temp_str(multigen_str_lstrip_chars(__VA_ARGS__))
#define multigen_str_replace(...) mgen_temp_str(multigen_str_replace(__VA_ARGS__))
#define multigen_str_replace_count(...) mgen_temp_str(multigen_str_replace_count(__VA_ARGS__))
#define multigen_str_rstrip(...) mgen_temp_str(multigen_str_rstrip(__VA_ARGS__))
#define multigen_str_rstrip_chars(...) mgen_temp_str(multigen_str_rstrip_chars(__VA_ARGS__))
#define multigen_str_slice(...) mgen_temp_str(multigen_str_slice(__VA_ARGS__))
#define multigen_str_slice_step(...) mgen_temp_str(multigen_str_slice_step(__VA_ARGS__))
#define multigen_str_strip(...) mgen_temp_str(multigen_str_strip(__VA_ARGS__))
#define multigen_str_strip_chars(...) mgen_temp_str(multigen_str_strip_chars(__VA_ARGS__))
#define multigen_str_upper(...) mgen_temp_str(multigen_str_upper(__VA_ARGS__))

#endif  // MGEN_SCOPE_H
