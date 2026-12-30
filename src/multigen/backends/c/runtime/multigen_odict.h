/*
 * Insertion-ordered map template, for dicts with scalar keys.
 *
 * Python dicts iterate in insertion order; an STC hmap iterates in hash order.
 * Entries live in an array in insertion order; an STC hmap, declared by the
 * includer as MGEN_ODICT_T##_index, maps each key to its entry's position.
 * Member names follow STC, so generated code reads entries as ref->first/second.
 *
 * Usage, once per map type, after declaring the index map:
 *   #define MGEN_ODICT_T map_int_int
 *   #define MGEN_ODICT_K int
 *   #define MGEN_ODICT_V int
 *   #include "multigen_odict.h"
 *
 * A map that owns its values also defines MGEN_ODICT_COPY(v) and MGEN_ODICT_DROP(v), and one that owns its keys
 * MGEN_ODICT_KEY_COPY(k) and MGEN_ODICT_KEY_DROP(k). The index only borrows the keys of the entries.
 *
 * No include guard: each inclusion declares one map type.
 */

#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include "multigen_error_handling.h"

#ifndef MGEN_ODICT_JOIN
#define MGEN_ODICT_JOIN_(a, b) a##b
#define MGEN_ODICT_JOIN(a, b) MGEN_ODICT_JOIN_(a, b)
#endif

#ifndef MGEN_ODICT_COPY
#define MGEN_ODICT_COPY(v) (v)
#define MGEN_ODICT_DROP(v) ((void)0)
#endif

#ifndef MGEN_ODICT_KEY_COPY
#define MGEN_ODICT_KEY_COPY(k) (k)
#define MGEN_ODICT_KEY_DROP(k) ((void)0)
#endif

#define MGEN_ODICT_M(name) MGEN_ODICT_JOIN(MGEN_ODICT_T, name)
#define MGEN_ODICT_INDEX MGEN_ODICT_M(_index)

typedef struct {
    MGEN_ODICT_K first;
    MGEN_ODICT_V second;
} MGEN_ODICT_M(_value);

typedef struct {
    MGEN_ODICT_M(_value)* data;
    intptr_t size;
    intptr_t capacity;
    intptr_t removals;
    MGEN_ODICT_INDEX index;
} MGEN_ODICT_T;

/* Keeps the map and its size: Python raises if a loop body adds a key. */
typedef struct {
    MGEN_ODICT_M(_value)* ref;
    MGEN_ODICT_M(_value)* end;
    const MGEN_ODICT_T* map;
    intptr_t size, removals;
} MGEN_ODICT_M(_iter);

static inline intptr_t MGEN_ODICT_M(_size)(const MGEN_ODICT_T* self) {
    return self->size;
}

static inline const MGEN_ODICT_M(_value)* MGEN_ODICT_M(_get)(const MGEN_ODICT_T* self, MGEN_ODICT_K key) {
    const MGEN_ODICT_JOIN(MGEN_ODICT_INDEX, _value)* slot = MGEN_ODICT_JOIN(MGEN_ODICT_INDEX, _get)(&self->index, key);
    return slot ? &self->data[slot->second] : NULL;
}

static inline MGEN_ODICT_V MGEN_ODICT_M(_get_or)(const MGEN_ODICT_T* self, MGEN_ODICT_K key, MGEN_ODICT_V other) {
    const MGEN_ODICT_M(_value)* found = MGEN_ODICT_M(_get)(self, key);
    return found ? found->second : other;
}

static inline int MGEN_ODICT_M(_contains)(const MGEN_ODICT_T* self, MGEN_ODICT_K key) {
    return MGEN_ODICT_JOIN(MGEN_ODICT_INDEX, _contains)(&self->index, key);
}

/* d[key] = value: a new key goes last; an existing key keeps its position. */
static inline MGEN_ODICT_M(_value)* MGEN_ODICT_M(_insert_or_assign)(MGEN_ODICT_T* self, MGEN_ODICT_K key,
                                                                   MGEN_ODICT_V value) {
    MGEN_ODICT_JOIN(MGEN_ODICT_INDEX, _result) slot =
        MGEN_ODICT_JOIN(MGEN_ODICT_INDEX, _insert)(&self->index, key, (intptr_t)self->size);
    if (!slot.ref) {
        abort();
    }
    value = MGEN_ODICT_COPY(value);  // Before the drop: it may be the old value.
    if (!slot.inserted) {
        MGEN_ODICT_DROP(self->data[slot.ref->second].second);
        self->data[slot.ref->second].second = value;
        return &self->data[slot.ref->second];
    }
    if (self->size == self->capacity) {
        intptr_t capacity = self->capacity ? self->capacity * 2 : 8;
        MGEN_ODICT_M(_value)* data = (MGEN_ODICT_M(_value)*)realloc(self->data, (size_t)capacity * sizeof *data);
        if (!data) {
            abort();
        }
        self->data = data;
        self->capacity = capacity;
    }
    self->data[self->size].first = MGEN_ODICT_KEY_COPY(key);
    self->data[self->size].second = value;
    return &self->data[self->size++];
}

/* The entry that popitem() removes. */
static inline const MGEN_ODICT_M(_value)* MGEN_ODICT_M(_last)(const MGEN_ODICT_T* self) {
    if (!self->size) MGEN_RAISE(MGEN_KEY_ERROR, "'popitem(): dictionary is empty'");
    return &self->data[self->size - 1];
}

static inline MGEN_ODICT_M(_iter) MGEN_ODICT_M(_begin)(const MGEN_ODICT_T* self) {
    MGEN_ODICT_M(_iter) it = {self->size ? self->data : NULL, self->data + self->size, self, self->size, self->removals};
    return it;
}

static inline void MGEN_ODICT_M(_next)(MGEN_ODICT_M(_iter)* it) {
    if (it->map->size != it->size) {
        MGEN_RAISE(MGEN_ERROR_RUNTIME, "dictionary changed size during iteration");
    }
    if (it->map->removals != it->removals) {
        mgen_unsupported("a dict's keys changed during iteration");
    }
    if (++it->ref == it->end) {
        it->ref = NULL;
    }
}

/* Entries after the key move down one place, so the cost grows with their number. */
static inline bool MGEN_ODICT_M(_erase)(MGEN_ODICT_T* self, MGEN_ODICT_K key) {
    const MGEN_ODICT_JOIN(MGEN_ODICT_INDEX, _value)* slot = MGEN_ODICT_JOIN(MGEN_ODICT_INDEX, _get)(&self->index, key);
    if (!slot) return false;
    intptr_t at = slot->second;
    MGEN_ODICT_DROP(self->data[at].second);
    MGEN_ODICT_JOIN(MGEN_ODICT_INDEX, _erase)(&self->index, key);
    MGEN_ODICT_KEY_DROP(self->data[at].first);
    self->size--;
    self->removals++;
    for (; at < self->size; at++) {
        self->data[at] = self->data[at + 1];
        MGEN_ODICT_JOIN(MGEN_ODICT_INDEX, _get_mut)(&self->index, self->data[at].first)->second = at;
    }
    return true;
}

static inline void MGEN_ODICT_M(_clear)(MGEN_ODICT_T* self) {
    for (intptr_t at = 0; at < self->size; at++) {
        MGEN_ODICT_DROP(self->data[at].second);
        MGEN_ODICT_KEY_DROP(self->data[at].first);
    }
    MGEN_ODICT_JOIN(MGEN_ODICT_INDEX, _clear)(&self->index);
    self->size = 0;
    self->removals++;
}

static inline void MGEN_ODICT_M(_drop)(MGEN_ODICT_T* self) {
    for (intptr_t at = 0; at < self->size; at++) {
        MGEN_ODICT_DROP(self->data[at].second);
        MGEN_ODICT_KEY_DROP(self->data[at].first);
    }
    MGEN_ODICT_JOIN(MGEN_ODICT_INDEX, _drop)(&self->index);
    free(self->data);
    memset(self, 0, sizeof *self);
}

#undef MGEN_ODICT_M
#undef MGEN_ODICT_INDEX
#undef MGEN_ODICT_T
#undef MGEN_ODICT_K
#undef MGEN_ODICT_V
#undef MGEN_ODICT_COPY
#undef MGEN_ODICT_DROP
#undef MGEN_ODICT_KEY_COPY
#undef MGEN_ODICT_KEY_DROP
