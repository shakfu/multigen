/**
 * MultiGen Runtime Library - Cycles of instances, by trial deletion
 *
 * Subtract from each count the references found inside the graph. What remains comes from outside: a local, a
 * temporary, or an object the graph does not include. Objects that no outside reference leads to are garbage.
 * A reference the traversal misses keeps an object alive, so an omission leaks and never frees early.
 */

#include "multigen_cycles.h"

typedef struct {
    mgen_instance_t* object;
    mgen_traverse_t traverse;
    long long refs;     // The object's count. Its own field holds -1 - (position in `met`) during a collection.
    long long outside;  // References not found in the graph yet; positive once the object is known to be reachable.
    size_t next;        // The next reachable object to traverse.
} met_t;

#define NONE ((size_t)-1)

size_t mgen_cyclic_count, mgen_cyclic_limit = MGEN_CYCLE_LIMIT;

static mgen_cyclic_class_t* classes;
static met_t* met;  // Kept for the next collection: 40 bytes for each instance alive at the peak.
static size_t met_count, met_capacity;
static size_t to_traverse;
static bool marking;

void mgen_know_class(mgen_cyclic_class_t* type) {
    type->known = true;
    type->next = classes;
    classes = type;
}

static void reserve(size_t capacity) {
    met_capacity = capacity;
    met = realloc(met, capacity * sizeof *met);
    if (!met) abort();
}

static void meet(mgen_instance_t* object, mgen_traverse_t traverse) {
    if (met_count == met_capacity) reserve(met_capacity * 2);
    met[met_count] = (met_t){object, traverse, object->refs, object->refs, NONE};
    object->refs = -1 - (long long)met_count++;
}

static void mark(size_t at) {
    met[at].outside = 1;
    met[at].next = to_traverse;
    to_traverse = at;
}

void mgen_visit(void* object, mgen_traverse_t traverse) {
    mgen_instance_t* instance = object;
    if (!instance) return;
    if (instance->refs > 0) meet(instance, traverse);  // A container: every instance was met first.
    size_t at = (size_t)(-1 - instance->refs);
    if (!marking) {
        met[at].outside--;
    } else if (met[at].outside == 0) {
        mark(at);
    }
}

void mgen_collect_cycles(void) {
    if (mgen_cyclic_count == 0) return;
    met_count = 0;
    if (met_capacity < mgen_cyclic_count) reserve(mgen_cyclic_count);
    for (mgen_cyclic_class_t* type = classes; type; type = type->next) {
        for (mgen_cyclic_t* object = type->instances; object; object = object->next) {
            meet(&object->instance, type->traverse);
        }
    }
    marking = false;
    for (size_t at = 0; at < met_count; at++) met[at].traverse(met[at].object);  // It may add containers.

    marking = true;
    to_traverse = NONE;
    for (size_t at = 0; at < met_count; at++) {
        if (met[at].outside > 0) mark(at);
    }
    while (to_traverse != NONE) {
        met_t* reached = &met[to_traverse];
        to_traverse = reached->next;
        reached->traverse(reached->object);
    }

    // Each garbage object gets one more reference, so releasing it through another one does not free it twice.
    size_t dead = 0;
    for (size_t at = 0; at < met_count; at++) {
        met[at].object->refs = met[at].refs;
        if (met[at].outside == 0) {
            met[at].object->refs++;
            met[dead++].object = met[at].object;
        }
    }
    for (size_t at = 0; at < dead; at++) met[at].object->destroy(met[at].object);
    for (size_t at = 0; at < dead; at++) mgen_instance_reclaim(met[at].object);

    // In proportion to the survivors: the cost of a collection is then a constant per instance made.
    mgen_cyclic_limit = mgen_cyclic_count + mgen_cyclic_count / (MGEN_CYCLE_LIMIT ? 1 : 64);
    if (mgen_cyclic_limit < MGEN_CYCLE_LIMIT) mgen_cyclic_limit = MGEN_CYCLE_LIMIT;
}
