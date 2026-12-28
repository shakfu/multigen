/**
 * MultiGen Runtime Library - Ownership in generated code
 *
 * Frees what a Python program would drop. Included by generated code only, after the headers it wraps.
 *
 * - A string the runtime allocates is a temporary: it joins `mgen_temps`, and each statement ends by
 *   releasing the temporaries it made.
 * - A str local or field owns its text: it takes over the newest temporary, or copies.
 * - A new instance is a temporary too. Whatever stores it adds a reference, so it outlives the statement.
 * - Instances in a cycle are freed by multigen_cycles.h.
 * - A list, dict or set is a box: its value follows its count. Names, fields and elements share a pointer to the value.
 * - MGEN_OWN and MGEN_KEEP register a local in `mgen_owners`. Leaving its C scope drops it, as does a throw past it.
 */

#ifndef MGEN_SCOPE_H
#define MGEN_SCOPE_H

#include <stdlib.h>
#include <string.h>

#include "multigen_cycles.h"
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

/* MGEN_OWN for a pointer that is never rebound. Its own address is not taken, so C can hold it in a register. */
#define MGEN_KEEP(name, drop_object) \
    void* __mgen_kept_##name = name; \
    MGEN_OWN(__mgen_kept_##name, drop_object)

/* A list whose elements are held aside while sort() computes its keys: Python shows the list empty meanwhile. */
typedef struct {
    void* list;
    void* held;
    size_t size;
} mgen_sorting_t;

static inline void mgen_sort_end(void* slot) {
    mgen_sorting_t* sorting = slot;
    memcpy(sorting->list, sorting->held, sorting->size);
}

/* Hand a reference the caller holds to the running statement, which releases it at its end. */
static inline void* mgen_temp_own(void* object) {
    mgen_temps_add(object, mgen_release_temp);
    return object;
}

/* Keep an instance read from a field or element until the statement ends: a call may remove it from there. */
static inline void* mgen_temp_hold(void* object) {
    return mgen_temp_own(mgen_retain(object));
}

/* An instance whose field or method is about to be used: None raises AttributeError. */
#define MGEN_SOME(object, attribute) MGEN_SOME_OR(object, mgen_raise_none(attribute))

/* The same, where None runs another failure. */
#define MGEN_SOME_OR(object, failure) ({ \
    __auto_type __mgen_some = (object); \
    if (!__mgen_some) failure; \
    __mgen_some; \
})

/* Store an instance pointer. The value comes first: it may move the slot, or be reached through the old one. */
#define MGEN_SET(slot, value) do { \
    void* __mgen_new = (value); \
    __typeof__(slot)* __mgen_slot = &(slot); \
    void* __mgen_old = *__mgen_slot; \
    *__mgen_slot = __mgen_new; \
    mgen_release(__mgen_old); \
} while (0)

/* An empty container with one reference, which the caller holds. The count precedes the address returned. */
static inline void* mgen_box_new(size_t size, void (*destroy)(void*)) {
    return (mgen_instance_t*)multigen_new_instance(sizeof(mgen_instance_t) + size, destroy) + 1;
}

/* As mgen_box_new, for a list: it reuses the memory of a dead one. */
static inline void* mgen_list_new(void (*destroy)(void*)) {
    mgen_instance_t* list = mgen_list_pool;
    if (!list) return mgen_box_new(MGEN_LIST_SIZE - sizeof(mgen_instance_t), destroy);
    mgen_list_pool = list->next;
    memset(list, 0, MGEN_LIST_SIZE);
    list->refs = 1;
    list->destroy = destroy;
    return list + 1;
}

static inline void* mgen_box_retain(const void* value) {
    if (value) ((mgen_instance_t*)value)[-1].refs++;
    return (void*)value;
}

static inline void mgen_box_release(const void* value) {
    if (value) mgen_release((mgen_instance_t*)value - 1);
}

/* Releases the container a local, or an element of a list, holds, given the address of the pointer to it. */
static inline void mgen_box_release_slot(void* slot) {
    void* value;
    memcpy(&value, slot, sizeof value);
    mgen_box_release(value);
}

/* As mgen_temp_own and mgen_temp_hold. */
static inline void* mgen_box_temp(void* value) {
    mgen_temps_add((mgen_instance_t*)value - 1, mgen_release_temp);
    return value;
}
static inline void* mgen_box_hold(const void* value) {
    return mgen_box_temp(mgen_box_retain(value));
}

/* As MGEN_SET. */
#define MGEN_BOX_SET(slot, value) do { \
    void* __mgen_new = (value); \
    __typeof__(slot)* __mgen_slot = &(slot); \
    void* __mgen_old = *__mgen_slot; \
    *__mgen_slot = __mgen_new; \
    mgen_box_release(__mgen_old); \
} while (0)

/* Defines how a container type is made: empty, or from a value that the box takes over. */
#define MGEN_BOX(T) \
    static inline void T##_destroy(void* header) { T##_drop((T*)((mgen_instance_t*)header + 1)); } \
    static inline T* T##_new(void) { return (T*)mgen_box_new(sizeof(T), T##_destroy); } \
    MGEN_BOX_FROM(T)
#define MGEN_LIST(T) \
    _Static_assert(sizeof(T) + sizeof(mgen_instance_t) == MGEN_LIST_SIZE, "a list object has another size"); \
    static inline void T##_destroy(void* header) { \
        T##_drop((T*)((mgen_instance_t*)header + 1)); \
        ((mgen_instance_t*)header)->destroy = NULL; /* mgen_instance_free keeps its memory for the next list. */ \
    } \
    static inline T* T##_new(void) { return (T*)mgen_list_new(T##_destroy); } \
    MGEN_BOX_FROM(T)
#define MGEN_BOX_FROM(T) \
    static inline T* T##_box(T value) { \
        T* box = T##_new(); \
        *box = value; \
        return box; \
    }

/* Runs before each step of a loop over a set, whose table an insertion may move. */
static inline void mgen_check_set_size(ptrdiff_t now, ptrdiff_t before) {
    if (now != before) MGEN_RAISE(MGEN_ERROR_RUNTIME, "Set changed size during iteration");
}

/* Orders list[str] elements: strcmp on UTF-8 gives Python's code point order. */
#define MGEN_DEFINE_COMPARE_CSTR \
    static inline int mgen_compare_cstr(const void* a, const void* b) { \
        return strcmp(cstr_str((const cstr*)a), cstr_str((const cstr*)b)); \
    }

/* str.split(), the lines of a file and sys.argv, for a program that declares vec_cstr. */
#define MGEN_DEFINE_SPLIT \
    static inline vec_cstr* multigen_lines(FILE* f) { \
        vec_cstr lines = {0}; \
        for (;;) { \
            char* line = (multigen_file_readline)(f); \
            bool ended = *line == 0; \
            if (!ended) vec_cstr_push(&lines, cstr_from(line)); \
            free(line); \
            if (ended) return vec_cstr_box(lines); \
        } \
    } \
    static inline vec_cstr* multigen_arguments(void) { \
        vec_cstr given = {0}; \
        for (int i = 0; i < mgen_argument_count; i++) vec_cstr_push(&given, cstr_from(mgen_argument_values[i])); \
        return vec_cstr_box(given); \
    } \
    static inline vec_cstr* multigen_str_split(const char* text, const char* sep) { \
        vec_cstr words = {0}; \
        size_t size; \
        for (const char* word; (word = multigen_str_split_next(&text, sep, &size));) \
            vec_cstr_push(&words, cstr_from_n(word, (isize)size)); \
        return vec_cstr_box(words); \
    } \
    static inline vec_cstr* multigen_fields_list(multigen_fields_t fields) { \
        vec_cstr words = {0}; \
        for (size_t i = 0; i < fields.count; i++) \
            vec_cstr_push(&words, cstr_from_n(fields.items[i].start, (isize)fields.items[i].size)); \
        free(fields.items); \
        return vec_cstr_box(words); \
    }

/* Every runtime function that returns a new string. A macro does not expand inside its own expansion. */
#define multigen_chr(...) mgen_temp_str(multigen_chr(__VA_ARGS__))
#define multigen_file_read(...) mgen_temp_str(multigen_file_read(__VA_ARGS__))
#define multigen_file_readline(...) mgen_temp_str(multigen_file_readline(__VA_ARGS__))
#define multigen_spec_float(...) mgen_temp_str(multigen_spec_float(__VA_ARGS__))
#define multigen_spec_int(...) mgen_temp_str(multigen_spec_int(__VA_ARGS__))
#define multigen_spec_str(...) mgen_temp_str(multigen_spec_str(__VA_ARGS__))
#define multigen_input(...) mgen_temp_str(multigen_input(__VA_ARGS__))
#define multigen_int_to_string(...) mgen_temp_str(multigen_int_to_string(__VA_ARGS__))
#define multigen_pyformat_str(...) mgen_temp_str(multigen_pyformat_str(__VA_ARGS__))
#define multigen_sb_finish(...) mgen_temp_str(multigen_sb_finish(__VA_ARGS__))
#define multigen_sprintf_string(...) mgen_temp_str(multigen_sprintf_string(__VA_ARGS__))
#define multigen_str_capitalize(...) mgen_temp_str(multigen_str_capitalize(__VA_ARGS__))
#define multigen_str_center(...) mgen_temp_str(multigen_str_center(__VA_ARGS__))
#define multigen_str_char_at(...) mgen_temp_str(multigen_str_char_at(__VA_ARGS__))
#define multigen_str_concat(...) mgen_temp_str(multigen_str_concat(__VA_ARGS__))
#define multigen_str_index(...) mgen_temp_str(multigen_str_index(__VA_ARGS__))
#define multigen_str_ljust(...) mgen_temp_str(multigen_str_ljust(__VA_ARGS__))
#define multigen_str_join(...) mgen_temp_str(multigen_str_join(__VA_ARGS__))
#define multigen_str_lower(...) mgen_temp_str(multigen_str_lower(__VA_ARGS__))
#define multigen_str_lstrip(...) mgen_temp_str(multigen_str_lstrip(__VA_ARGS__))
#define multigen_str_lstrip_chars(...) mgen_temp_str(multigen_str_lstrip_chars(__VA_ARGS__))
#define multigen_str_removeprefix(...) mgen_temp_str(multigen_str_removeprefix(__VA_ARGS__))
#define multigen_str_removesuffix(...) mgen_temp_str(multigen_str_removesuffix(__VA_ARGS__))
#define multigen_str_repeat(...) mgen_temp_str(multigen_str_repeat(__VA_ARGS__))
#define multigen_str_replace(...) mgen_temp_str(multigen_str_replace(__VA_ARGS__))
#define multigen_str_replace_count(...) mgen_temp_str(multigen_str_replace_count(__VA_ARGS__))
#define multigen_str_rjust(...) mgen_temp_str(multigen_str_rjust(__VA_ARGS__))
#define multigen_str_rstrip(...) mgen_temp_str(multigen_str_rstrip(__VA_ARGS__))
#define multigen_str_rstrip_chars(...) mgen_temp_str(multigen_str_rstrip_chars(__VA_ARGS__))
#define multigen_str_swapcase(...) mgen_temp_str(multigen_str_swapcase(__VA_ARGS__))
#define multigen_str_title(...) mgen_temp_str(multigen_str_title(__VA_ARGS__))
#define multigen_str_zfill(...) mgen_temp_str(multigen_str_zfill(__VA_ARGS__))
#define multigen_str_slice(...) mgen_temp_str(multigen_str_slice(__VA_ARGS__))
#define multigen_str_slice_step(...) mgen_temp_str(multigen_str_slice_step(__VA_ARGS__))
#define multigen_str_strip(...) mgen_temp_str(multigen_str_strip(__VA_ARGS__))
#define multigen_str_strip_chars(...) mgen_temp_str(multigen_str_strip_chars(__VA_ARGS__))
#define multigen_str_upper(...) mgen_temp_str(multigen_str_upper(__VA_ARGS__))

#endif  // MGEN_SCOPE_H
