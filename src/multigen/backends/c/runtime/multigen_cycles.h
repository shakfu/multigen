/**
 * MultiGen Runtime Library - Cycles of instances
 *
 * A reference count never reaches 0 in a cycle. Classes whose fields can lead back to an instance of the same class
 * keep a list of their live instances. When enough of them exist, mgen_collect_cycles frees the unreachable ones.
 */

#ifndef MGEN_CYCLES_H
#define MGEN_CYCLES_H

#include "multigen_error_handling.h"
#include "multigen_python_ops.h"

/* Calls mgen_visit for each instance and container that an object holds a reference to and that may be in a cycle. */
typedef void (*mgen_traverse_t)(void* object);

/* The header of an instance of such a class. */
typedef struct mgen_cyclic {
    mgen_instance_t instance;
    struct mgen_cyclic* next;
    struct mgen_cyclic** link;  // The pointer that leads here: the list's head, or the previous instance's `next`.
} mgen_cyclic_t;

typedef struct mgen_cyclic_class {
    mgen_traverse_t traverse;
    mgen_cyclic_t* instances;
    struct mgen_cyclic_class* next;
    bool known;
} mgen_cyclic_class_t;

/* Collect when this many instances exist. 0 tests the collector: it collects before each new
 * instance while fewer than 64 exist. */
#ifndef MGEN_CYCLE_LIMIT
#define MGEN_CYCLE_LIMIT 1000
#endif

extern size_t mgen_cyclic_count, mgen_cyclic_limit;

void mgen_visit(void* object, mgen_traverse_t traverse);
void mgen_collect_cycles(void);
void mgen_know_class(mgen_cyclic_class_t* type);

/* As multigen_new_instance. It collects first: the new instance's fields are not set yet. */
static inline void* mgen_new_cyclic(size_t size, void (*destroy)(void*), mgen_cyclic_class_t* type) {
    if (mgen_cyclic_count >= mgen_cyclic_limit) mgen_collect_cycles();
    if (!type->known) mgen_know_class(type);
    mgen_cyclic_t* object = (mgen_cyclic_t*)multigen_new_instance(size, destroy);
    object->next = type->instances;
    object->link = &type->instances;
    if (object->next) object->next->link = &object->next;
    type->instances = object;
    mgen_cyclic_count++;
    return object;
}

/* Take a dead instance off its class's list. */
static inline void mgen_forget_cyclic(void* dead) {
    mgen_cyclic_t* object = (mgen_cyclic_t*)dead;
    *object->link = object->next;
    if (object->next) object->next->link = object->link;
    mgen_cyclic_count--;
}

/* As mgen_visit, for a container: its count precedes its value. */
static inline void mgen_visit_box(const void* value, mgen_traverse_t traverse) {
    if (value) mgen_visit((mgen_instance_t*)value - 1, traverse);
}

#endif  // MGEN_CYCLES_H
