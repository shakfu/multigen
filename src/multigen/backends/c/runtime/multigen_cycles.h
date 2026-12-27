/**
 * MultiGen Runtime Library - Cycles of instances
 *
 * A reference count never reaches 0 in a cycle. Classes whose fields can lead back to an instance of the same class
 * keep their live instances in lists, and mgen_cycles_tick looks for unreachable ones, a slice at a time.
 */

#ifndef MGEN_CYCLES_H
#define MGEN_CYCLES_H

#include "multigen_error_handling.h"
#include "multigen_python_ops.h"

/* Calls mgen_visit for each instance and container that an object holds a reference to and that may be in a cycle. */
typedef void (*mgen_traverse_t)(void* object);

typedef struct mgen_links {
    struct mgen_links *next, *before;
} mgen_links_t;

/* The header of an instance of such a class. */
typedef struct {
    mgen_instance_t instance;
    mgen_links_t links;  // A ring, which begins with the list itself.
    uint32_t found;      // References to it that the current round has met.
    uint16_t state;      // The list it is on, or for a young one the batch.
    uint16_t type;
} mgen_cyclic_t;

typedef struct {
    mgen_traverse_t traverse;
    uint16_t id;  // 0 until the first instance.
} mgen_cyclic_class_t;

/* New instances are checked once this many were made. 0 tests the collector: it checks every instance
 * before each new one while fewer than 64 exist. */
#ifndef MGEN_CYCLE_LIMIT
#define MGEN_CYCLE_LIMIT 1000
#endif

extern mgen_links_t mgen_young;    // The latest batch of new instances.
extern uint16_t mgen_young_batch;  // Its number.
extern size_t mgen_cyclic_count;   // All instances alive.
extern size_t mgen_cyclic_due;     // New instances until the next tick.

void mgen_visit(void* object, mgen_traverse_t traverse);
void mgen_visit_container(mgen_instance_t* container, mgen_traverse_t traverse);
void mgen_cycles_tick(void);
void mgen_know_class(mgen_cyclic_class_t* type);

static inline void mgen_link_after(mgen_links_t* list, mgen_links_t* links) {
    links->next = list->next;
    links->before = list;
    list->next->before = links;
    list->next = links;
}

static inline void mgen_unlink(mgen_links_t* links) {
    links->before->next = links->next;
    links->next->before = links->before;
}

/* As multigen_new_instance. It collects first: the new instance's fields are not set yet. */
static inline void* mgen_new_cyclic(size_t size, void (*destroy)(void*), mgen_cyclic_class_t* type) {
    if (mgen_cyclic_due == 0) mgen_cycles_tick();
    else mgen_cyclic_due--;
    if (!type->id) mgen_know_class(type);
    mgen_cyclic_t* object = (mgen_cyclic_t*)multigen_new_instance(size, destroy);
    object->type = type->id;
    object->state = mgen_young_batch;
    mgen_link_after(&mgen_young, &object->links);
    mgen_cyclic_count++;
    return object;
}

/* Take a dead instance off its list. */
static inline void mgen_forget_cyclic(void* dead) {
    mgen_unlink(&((mgen_cyclic_t*)dead)->links);
    mgen_cyclic_count--;
}

/* As mgen_visit, for a container: its count precedes its value. */
static inline void mgen_visit_box(const void* value, mgen_traverse_t traverse) {
    if (value) mgen_visit_container((mgen_instance_t*)value - 1, traverse);
}

#endif  // MGEN_CYCLES_H
