/*
 * String-keyed map template: owns its keys (strdup/free) and iterates in insertion order,
 * as Python dicts do. Chained hash table that doubles its buckets past a load of 0.75.
 *
 * Usage, once per value type:
 *   #define MGEN_STR_MAP_T map_str_int
 *   #define MGEN_STR_MAP_V long long
 *   #include "multigen_str_map.h"
 *
 * A map that owns its values also defines MGEN_STR_MAP_COPY(v) and MGEN_STR_MAP_DROP(v).
 * A zeroed map is empty. The interface is that of multigen_odict.h, so generated code treats both alike.
 *
 * No include guard: each inclusion declares one map type.
 */

#include <stdbool.h>
#include <stddef.h>
#include <stdlib.h>
#include <string.h>

#include "multigen_error_handling.h"

#ifndef MGEN_STR_MAP_JOIN
#define MGEN_STR_MAP_JOIN_(a, b) a##b
#define MGEN_STR_MAP_JOIN(a, b) MGEN_STR_MAP_JOIN_(a, b)

/* djb2 */
static inline size_t multigen_str_map_hash(const char* s) {
    size_t hash = 5381;
    for (unsigned char c; (c = (unsigned char)*s++);) {
        hash = hash * 33 + c;
    }
    return hash;
}

static inline void* multigen_str_map_alloc(void* p, size_t size) {
    p = realloc(p, size);
    if (!p) {
        abort();  // Continuing would drop the entry silently.
    }
    return p;
}
#endif

#ifndef MGEN_STR_MAP_COPY
#define MGEN_STR_MAP_COPY(v) (v)
#define MGEN_STR_MAP_DROP(v) ((void)0)
#endif

#define MGEN_STR_MAP_M(name) MGEN_STR_MAP_JOIN(MGEN_STR_MAP_T, name)
#define MGEN_STR_MAP_ENTRY MGEN_STR_MAP_M(_value)

typedef struct MGEN_STR_MAP_M(_entry) {
    char* first;
    MGEN_STR_MAP_V second;
    struct MGEN_STR_MAP_M(_entry)* next;  // Bucket chain
    struct MGEN_STR_MAP_M(_entry)* order_next;  // Insertion order
    struct MGEN_STR_MAP_M(_entry)* order_prev;
} MGEN_STR_MAP_ENTRY;

typedef struct {
    MGEN_STR_MAP_ENTRY** buckets;
    size_t bucket_count;
    size_t size;
    size_t removals;
    MGEN_STR_MAP_ENTRY* first;
    MGEN_STR_MAP_ENTRY* last;
} MGEN_STR_MAP_T;

/* The map must have buckets. */
static inline MGEN_STR_MAP_ENTRY** MGEN_STR_MAP_M(_slot)(const MGEN_STR_MAP_T* map, const char* key) {
    MGEN_STR_MAP_ENTRY** slot = &map->buckets[multigen_str_map_hash(key) % map->bucket_count];
    while (*slot && strcmp((*slot)->first, key) != 0) {
        slot = &(*slot)->next;
    }
    return slot;
}

static inline void MGEN_STR_MAP_M(_grow)(MGEN_STR_MAP_T* map) {
    size_t count = map->bucket_count ? map->bucket_count * 2 : 16;
    MGEN_STR_MAP_ENTRY** buckets = (MGEN_STR_MAP_ENTRY**)multigen_str_map_alloc(NULL, count * sizeof *buckets);
    memset(buckets, 0, count * sizeof *buckets);
    for (MGEN_STR_MAP_ENTRY* e = map->first; e; e = e->order_next) {
        size_t index = multigen_str_map_hash(e->first) % count;
        e->next = buckets[index];
        buckets[index] = e;
    }
    free(map->buckets);
    map->buckets = buckets;
    map->bucket_count = count;
}

/* The key is copied. */
static inline MGEN_STR_MAP_ENTRY* MGEN_STR_MAP_M(_insert_or_assign)(MGEN_STR_MAP_T* map, const char* key,
                                                                      MGEN_STR_MAP_V value) {
    if (!map->bucket_count) MGEN_STR_MAP_M(_grow)(map);
    MGEN_STR_MAP_ENTRY** slot = MGEN_STR_MAP_M(_slot)(map, key);
    value = MGEN_STR_MAP_COPY(value);  // Before the drop: it may be the old value.
    if (*slot) {
        MGEN_STR_MAP_DROP((*slot)->second);
        (*slot)->second = value;
        return *slot;
    }
    MGEN_STR_MAP_ENTRY* entry = (MGEN_STR_MAP_ENTRY*)multigen_str_map_alloc(NULL, sizeof *entry);
    size_t length = strlen(key) + 1;
    entry->first = (char*)memcpy(multigen_str_map_alloc(NULL, length), key, length);
    entry->second = value;
    entry->next = NULL;
    entry->order_next = NULL;
    entry->order_prev = map->last;
    *slot = entry;
    if (map->last) {
        map->last->order_next = entry;
    } else {
        map->first = entry;
    }
    map->last = entry;
    if (++map->size * 4 > map->bucket_count * 3) {
        MGEN_STR_MAP_M(_grow)(map);
    }
    return entry;
}

/* The entry, or NULL if the key is absent. */
static inline const MGEN_STR_MAP_ENTRY* MGEN_STR_MAP_M(_get)(const MGEN_STR_MAP_T* map, const char* key) {
    return map->size ? *MGEN_STR_MAP_M(_slot)(map, key) : NULL;
}

static inline MGEN_STR_MAP_V MGEN_STR_MAP_M(_get_or)(const MGEN_STR_MAP_T* map, const char* key, MGEN_STR_MAP_V other) {
    const MGEN_STR_MAP_ENTRY* found = MGEN_STR_MAP_M(_get)(map, key);
    return found ? found->second : other;
}

static inline bool MGEN_STR_MAP_M(_contains)(const MGEN_STR_MAP_T* map, const char* key) {
    return MGEN_STR_MAP_M(_get)(map, key) != NULL;
}

static inline bool MGEN_STR_MAP_M(_erase)(MGEN_STR_MAP_T* map, const char* key) {
    if (!map->size) {
        return false;
    }
    MGEN_STR_MAP_ENTRY** slot = MGEN_STR_MAP_M(_slot)(map, key);
    MGEN_STR_MAP_ENTRY* entry = *slot;
    if (!entry) {
        return false;
    }
    *slot = entry->next;
    if (entry->order_prev) {
        entry->order_prev->order_next = entry->order_next;
    } else {
        map->first = entry->order_next;
    }
    if (entry->order_next) {
        entry->order_next->order_prev = entry->order_prev;
    } else {
        map->last = entry->order_prev;
    }
    MGEN_STR_MAP_DROP(entry->second);
    free(entry->first);
    free(entry);
    map->size--;
    map->removals++;
    return true;
}

/* The entry that popitem() removes. */
static inline const MGEN_STR_MAP_ENTRY* MGEN_STR_MAP_M(_last)(const MGEN_STR_MAP_T* map) {
    if (!map->size) MGEN_RAISE(MGEN_KEY_ERROR, "'popitem(): dictionary is empty'");
    return map->last;
}

/* Iterates in insertion order; keeps the size because Python raises if a loop body adds a key. */
typedef struct {
    MGEN_STR_MAP_ENTRY* ref;
    const MGEN_STR_MAP_T* map;
    size_t size, removals;
} MGEN_STR_MAP_M(_iter);

static inline MGEN_STR_MAP_M(_iter) MGEN_STR_MAP_M(_begin)(const MGEN_STR_MAP_T* map) {
    MGEN_STR_MAP_M(_iter) it = {map->first, map, map->size, map->removals};
    return it;
}

static inline void MGEN_STR_MAP_M(_next)(MGEN_STR_MAP_M(_iter) * it) {
    if (it->map->size != it->size) {
        MGEN_RAISE(MGEN_ERROR_RUNTIME, "dictionary changed size during iteration");
    }
    if (it->map->removals != it->removals) {
        mgen_unsupported("a dict's keys changed during iteration");  // it->ref may be freed.
    }
    it->ref = it->ref->order_next;
}

static inline size_t MGEN_STR_MAP_M(_size)(const MGEN_STR_MAP_T* map) {
    return map->size;
}

static inline void MGEN_STR_MAP_M(_clear)(MGEN_STR_MAP_T* map) {
    for (MGEN_STR_MAP_ENTRY* e = map->first; e;) {
        MGEN_STR_MAP_ENTRY* next = e->order_next;
        MGEN_STR_MAP_DROP(e->second);
        free(e->first);
        free(e);
        e = next;
    }
    if (map->buckets) memset(map->buckets, 0, map->bucket_count * sizeof *map->buckets);
    map->size = 0;
    map->removals++;
    map->first = map->last = NULL;
}

static inline void MGEN_STR_MAP_M(_drop)(MGEN_STR_MAP_T* map) {
    MGEN_STR_MAP_M(_clear)(map);
    free(map->buckets);
    memset(map, 0, sizeof *map);
}

#undef MGEN_STR_MAP_ENTRY
#undef MGEN_STR_MAP_M
#undef MGEN_STR_MAP_T
#undef MGEN_STR_MAP_V
#undef MGEN_STR_MAP_COPY
#undef MGEN_STR_MAP_DROP
