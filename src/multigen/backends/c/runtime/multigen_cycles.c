/**
 * MultiGen Runtime Library - Cycles of instances, by trial deletion
 *
 * check() decides about a set of objects in one step. It subtracts from each count the references found inside the
 * set. What remains comes from outside: a local, a temporary, or an object not in the set. Objects that no outside
 * reference leads to are garbage. This holds for any set, so a set that is too small leaks and never frees early.
 *
 * New instances are one such set, as most garbage is young. If they rarely include garbage, most batches skip this
 * check. The survivors are old. A round looks through the old
 * ones in slices, between which the program runs and may change them. The result is then only a guess, but it
 * includes everything that was garbage when the round began: the program cannot reach garbage, so it cannot change
 * it. check() then decides about the guessed ones, in small groups.
 */

#include "multigen_cycles.h"

#include <stddef.h>

#ifndef MGEN_CYCLE_TICK
#define MGEN_CYCLE_TICK 128  // New instances between two slices of a round.
#endif
#ifndef MGEN_CYCLE_WORK
#define MGEN_CYCLE_WORK 16  // References a slice follows for each of them.
#endif

/* The lists that instances are on. A round moves the old ones from list to list. The state of an instance on LATE may
 * still be the number of its batch, LISTS or higher. */
enum { OLD, COUNTED, REACHED, SUSPECT, UNSURE, LATE, LISTS };

/* What a round does next, and what mgen_visit does. */
typedef enum { IDLE, BEGIN, COUNT, REACH, CONFIRM, SETTLE, CHECK_COUNT, CHECK_REACH } phase_t;

typedef struct {
    mgen_instance_t* object;
    mgen_traverse_t traverse;
    long long refs;     // The object's count. Its own field holds -1 - (position in `met`) during a check.
    long long outside;  // References not found in the set yet; positive once the object is known to be reachable.
    size_t next;        // The next reachable object to traverse.
    bool counted;       // An instance, which is on a list; a container is not.
} met_t;

#define NONE ((size_t)-1)

mgen_links_t mgen_young = {&mgen_young, &mgen_young};
uint16_t mgen_young_batch = LISTS;
size_t mgen_cyclic_count, mgen_cyclic_due = MGEN_CYCLE_LIMIT;

#define EMPTY(list) [list] = {&lists[list], &lists[list]}
static mgen_links_t lists[LISTS] = {
    EMPTY(OLD), EMPTY(COUNTED), EMPTY(REACHED), EMPTY(SUSPECT), EMPTY(UNSURE), EMPTY(LATE),
};
static mgen_traverse_t* traversals;  // By class.
static uint16_t class_count;
static phase_t round_phase, visiting;
static size_t work;             // References followed in this slice.
static size_t made;             // Instances in the latest batch, dead ones included.
static size_t count_before;     // Instances alive when the batch began.
static unsigned to_skip, skips;  // Batches to pass over before the next check, and how many the last one set.
static size_t round_at = 2 * MGEN_CYCLE_LIMIT;  // The number of instances that starts a round.

static met_t* met;  // Kept for the next check.
static size_t met_count, met_capacity;
static size_t to_traverse;
static uint16_t member;  // Instances on this list join the set when a member refers to them.

/* The shared containers that this phase has traversed. */
static mgen_instance_t** seen;
static size_t seen_count, seen_capacity;

void mgen_know_class(mgen_cyclic_class_t* type) {
    if (class_count == UINT16_MAX) abort();
    type->id = ++class_count;
    traversals = realloc(traversals, (class_count + 1u) * sizeof *traversals);
    if (!traversals) abort();
    traversals[type->id] = type->traverse;
}

static void traverse(mgen_cyclic_t* object) { traversals[object->type](object); }

static mgen_cyclic_t* holder(mgen_links_t* links) {
    return (mgen_cyclic_t*)((char*)links - offsetof(mgen_cyclic_t, links));
}

/* The first instance on a list, or NULL. */
static mgen_cyclic_t* first(int list) { return lists[list].next == &lists[list] ? NULL : holder(lists[list].next); }

static void move(mgen_cyclic_t* object, uint16_t list) {
    mgen_unlink(&object->links);
    object->state = list;
    mgen_link_after(&lists[list], &object->links);
}

static bool see(mgen_instance_t* container) {
    if (seen_count * 2 >= seen_capacity) {
        mgen_instance_t** before = seen;
        size_t count = seen_capacity;
        seen_capacity = count ? count * 2 : 64;
        seen_count = 0;
        seen = calloc(seen_capacity, sizeof *seen);
        if (!seen) abort();
        for (size_t at = 0; at < count; at++) {
            if (before[at]) see(before[at]);
        }
        free(before);
    }
    size_t at = ((uintptr_t)container >> 4) * 0x9E3779B97F4A7C15ull & (seen_capacity - 1);
    while (seen[at] && seen[at] != container) at = (at + 1) & (seen_capacity - 1);
    if (seen[at]) return false;
    seen[at] = container;
    seen_count++;
    return true;
}

static void forget_seen(void) {
    free(seen);
    seen = NULL;
    seen_count = seen_capacity = 0;
}

static void meet(mgen_instance_t* object, mgen_traverse_t traversal, bool instance) {
    if (met_count == met_capacity) {
        met_capacity = met_capacity ? met_capacity * 2 : 256;
        met = realloc(met, met_capacity * sizeof *met);
        if (!met) abort();
    }
    met[met_count] = (met_t){object, traversal, object->refs, object->refs, NONE, instance};
    object->refs = -1 - (long long)met_count++;
}

static void mark(size_t at) {
    met[at].outside = 1;
    met[at].next = to_traverse;
    to_traverse = at;
}

static void visit_met(mgen_instance_t* object) {
    size_t at = (size_t)(-1 - object->refs);
    if (visiting == CHECK_COUNT) {
        met[at].outside--;
    } else if (met[at].outside == 0) {
        mark(at);
    }
}

void mgen_visit(void* object, mgen_traverse_t traversal) {
    mgen_cyclic_t* instance = object;
    if (!instance) return;
    work++;
    uint16_t state = instance->state;
    if (visiting == COUNT) {
        if (state == OLD || state == COUNTED) instance->found++;
    } else if (visiting == REACH) {
        if (state == COUNTED || state == SUSPECT) move(instance, REACHED);
    } else {
        if (instance->instance.refs > 0 && state == member) meet(&instance->instance, traversals[instance->type], true);
        if (instance->instance.refs < 0) visit_met(&instance->instance);
    }
    (void)traversal;
}

void mgen_visit_container(mgen_instance_t* container, mgen_traverse_t traversal) {
    work++;
    if (visiting == COUNT || visiting == REACH) {
        // Part of the instance that holds it, unless another one has shown it already.
        if (container->refs == 1 || see(container)) traversal(container);
    } else {
        if (container->refs > 0) meet(container, traversal, false);
        visit_met(container);
    }
}

/* Check at least `size` instances of a list, whose state is `state`, and those of the list that they lead to.
 * Free the garbage and move the others to the list `then`. Return the number of objects freed. */
static size_t check(mgen_links_t* list, uint16_t state, size_t size, uint16_t then) {
    met_count = 0;
    member = state;
    visiting = CHECK_COUNT;
    mgen_links_t* start = list->next;
    // It may add containers, and instances that follow later on the list.
    for (size_t at = 0;; at++) {
        while (at == met_count && start != list && met_count < size) {
            mgen_cyclic_t* object = holder(start);
            if (object->instance.refs > 0) meet(&object->instance, traversals[object->type], true);
            start = start->next;
        }
        if (at == met_count) break;
        met[at].traverse(met[at].object);
    }

    visiting = CHECK_REACH;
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
        mgen_instance_t* object = met[at].object;
        object->refs = met[at].refs;
        if (met[at].outside == 0) {
            object->refs++;
            met[dead++].object = object;
        } else if (met[at].counted) {
            ((mgen_cyclic_t*)object)->found = 0;
            move((mgen_cyclic_t*)object, then);
        }
    }
    for (size_t at = 0; at < dead; at++) met[at].object->destroy(met[at].object);
    for (size_t at = 0; at < dead; at++) mgen_instance_reclaim(met[at].object);
    work += met_count;
    return dead;
}

/* Continue the round until it has followed `size` references or is done. */
static void advance(size_t size) {
    work = 0;
    while (work < size && round_phase != IDLE) {
        mgen_cyclic_t* object;
        work++;
        visiting = round_phase;
        if (round_phase == BEGIN) {
            if ((object = first(LATE))) move(object, OLD);
            else round_phase = COUNT;
        } else if (round_phase == COUNT) {
            // Count the references that the old instances hold to each other.
            if ((object = first(OLD))) {
                move(object, COUNTED);
                traverse(object);
            } else {
                forget_seen();
                round_phase = REACH;
            }
        } else if (round_phase == REACH) {
            // An instance with more references is held from outside, and so is all that it leads to.
            if ((object = first(REACHED)) || (object = first(COUNTED))) {
                if (object->state == COUNTED && object->instance.refs <= (long long)object->found) {
                    move(object, SUSPECT);
                    continue;
                }
                object->found = 0;
                move(object, OLD);
                traverse(object);
            } else {
                forget_seen();
                round_phase = CONFIRM;
            }
        } else if (round_phase == CONFIRM) {
            if (first(SUSPECT)) check(&lists[SUSPECT], SUSPECT, size - work, UNSURE);
            else round_phase = SETTLE;
        } else {
            // One group of garbage may hold another, which then looked as if held from outside.
            check(&lists[UNSURE], UNSURE, NONE, OLD);
            // In proportion to the survivors: the cost of the rounds is then a constant per instance made.
            round_phase = IDLE;
            round_at = 2 * (mgen_cyclic_count > MGEN_CYCLE_LIMIT ? mgen_cyclic_count : MGEN_CYCLE_LIMIT);
        }
    }
}

/* End the latest batch of new instances: check it, or only make it part of the old ones. */
static void end_batch(void) {
    size_t grown = mgen_cyclic_count > count_before ? mgen_cyclic_count - count_before : 0;
    if (MGEN_CYCLE_LIMIT != 0 && (grown < made / 4 || to_skip > 0)) {
        // The counts free most of what the program drops, or the last checks found little.
        if (to_skip > 0) to_skip--;
        if (mgen_young.next != &mgen_young) {
            mgen_links_t* late = &lists[LATE];
            mgen_young.before->next = late->next;
            late->next->before = mgen_young.before;
            late->next = mgen_young.next;
            mgen_young.next->before = late;
            mgen_young = (mgen_links_t){&mgen_young, &mgen_young};
            if (++mgen_young_batch == 0) mgen_young_batch = LISTS;
        }
    } else {
        // A round knows nothing of the instances that become old while it counts.
        uint16_t then = round_phase == IDLE || round_phase == BEGIN ? OLD : LATE;
        size_t freed = check(&mgen_young, mgen_young_batch, NONE, then);
        skips = freed > made / 16 ? 0 : skips < 8 ? 2 * skips + 1 : skips;
        to_skip = skips;
    }
    count_before = mgen_cyclic_count;
    made = 0;
}

void mgen_cycles_tick(void) {
    if (MGEN_CYCLE_LIMIT == 0) {
        end_batch();
        round_phase = BEGIN;
        advance(NONE);
        mgen_cyclic_due = mgen_cyclic_count / 64;
        return;
    }
    made += round_phase == IDLE ? MGEN_CYCLE_LIMIT : MGEN_CYCLE_TICK;
    if (made >= MGEN_CYCLE_LIMIT) end_batch();
    if (round_phase == IDLE && mgen_cyclic_count >= round_at) round_phase = BEGIN;
    if (round_phase != IDLE) advance((size_t)MGEN_CYCLE_TICK * MGEN_CYCLE_WORK);
    mgen_cyclic_due = round_phase == IDLE ? MGEN_CYCLE_LIMIT : MGEN_CYCLE_TICK;
}
