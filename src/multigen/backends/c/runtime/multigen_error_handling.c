/**
 * MultiGen Runtime Library - Error Handling Implementation
 */

#define _POSIX_C_SOURCE 200809L

#include "multigen_error_handling.h"

#include <stdbool.h>
#include <stdarg.h>
#ifndef _WIN32
#include <pthread.h>
#endif

// Global error context
multigen_error_context_t multigen_last_error = {MGEN_OK, "", NULL, 0, NULL};

void multigen_set_error(multigen_error_t code, const char* message,
                   const char* file, int line, const char* function) {
    multigen_last_error.code = code;
    multigen_last_error.file = file;
    multigen_last_error.line = line;
    multigen_last_error.function = function;

    if (message) {
        strncpy(multigen_last_error.message, message, sizeof(multigen_last_error.message) - 1);
        multigen_last_error.message[sizeof(multigen_last_error.message) - 1] = '\0';
    } else {
        multigen_last_error.message[0] = '\0';
    }
}

void multigen_set_error_fmt(multigen_error_t code, const char* file, int line,
                       const char* function, const char* format, ...) {
    multigen_last_error.code = code;
    multigen_last_error.file = file;
    multigen_last_error.line = line;
    multigen_last_error.function = function;

    if (format) {
        va_list args;
        va_start(args, format);
        vsnprintf(multigen_last_error.message, sizeof(multigen_last_error.message), format, args);
        va_end(args);
    } else {
        multigen_last_error.message[0] = '\0';
    }
}

multigen_error_t multigen_get_last_error(void) {
    return multigen_last_error.code;
}

const char* multigen_get_last_error_message(void) {
    return multigen_last_error.message;
}

void multigen_clear_error(void) {
    multigen_last_error.code = MGEN_OK;
    multigen_last_error.message[0] = '\0';
    multigen_last_error.file = NULL;
    multigen_last_error.line = 0;
    multigen_last_error.function = NULL;
}

int multigen_has_error(void) {
    return multigen_last_error.code != MGEN_OK;
}

void multigen_print_error(void) {
    if (multigen_has_error()) {
        fprintf(stderr, "MultiGen Runtime Error [%s]: %s\n",
                multigen_error_name(multigen_last_error.code),
                multigen_last_error.message);

        if (multigen_last_error.file && multigen_last_error.function) {
            fprintf(stderr, "  at %s:%d in %s()\n",
                    multigen_last_error.file,
                    multigen_last_error.line,
                    multigen_last_error.function);
        }
    }
}

multigen_error_t multigen_errno_to_error(int errno_val) {
    switch (errno_val) {
        case ENOMEM:
            return MGEN_ERROR_MEMORY;
        case ENOENT:
            return MGEN_ERROR_FILE_NOT_FOUND;
        case EACCES:
        case EPERM:
            return MGEN_ERROR_PERMISSION;
        default:
            return MGEN_ERROR_IO;
    }
}

const char* multigen_error_name(multigen_error_t code) {
    if (code >= MGEN_ERROR_USER && mgen_user_exceptions) return mgen_user_exceptions[code - MGEN_ERROR_USER];
    switch (code) {
        case MGEN_OK:
            return "OK";
        case MGEN_ERROR_GENERIC:
            return "Exception";
        case MGEN_ERROR_MEMORY:
            return "MemoryError";
        case MGEN_ERROR_INDEX:
            return "IndexError";
        case MGEN_ERROR_KEY:
            return "KeyError";
        case MGEN_ERROR_VALUE:
            return "ValueError";
        case MGEN_ERROR_TYPE:
            return "TypeError";
        case MGEN_ERROR_IO:
            return "OSError";
        case MGEN_ERROR_FILE_NOT_FOUND:
            return "FileNotFoundError";
        case MGEN_ERROR_PERMISSION:
            return "PermissionError";
        case MGEN_ERROR_RUNTIME:
            return "RuntimeError";
        case MGEN_ERROR_ZERO_DIVISION:
            return "ZeroDivisionError";
        case MGEN_ERROR_ATTRIBUTE:
            return "AttributeError";
        case MGEN_ERROR_NOT_IMPLEMENTED:
            return "NotImplementedError";
        case MGEN_ERROR_ASSERTION:
            return "AssertionError";
        case MGEN_ERROR_EOF:
            return "EOFError";
        case MGEN_ERROR_NAME:
            return "NameError";
        case MGEN_ERROR_UNBOUND_LOCAL:
            return "UnboundLocalError";
        case MGEN_ERROR_EXIT:
            return "SystemExit";
        case MGEN_ERROR_RECURSION:
            return "RecursionError";
        default:
            return "UnknownError";
    }
}

// Exception handling implementation using setjmp/longjmp

// Global exception stack
mgen_try_t* mgen_tries = NULL;

mgen_temps_t mgen_temps;
mgen_owner_t* mgen_owners;

void mgen_temps_add(void* memory, void (*drop)(void*)) {
    if (mgen_temps.count == mgen_temps.capacity) {
        size_t capacity = mgen_temps.capacity ? mgen_temps.capacity * 2 : 64;
        mgen_temp_t* items = realloc(mgen_temps.items, capacity * sizeof *items);
        if (!items) abort();
        mgen_temps.items = items;
        mgen_temps.capacity = capacity;
    }
    mgen_temps.items[mgen_temps.count++] = (mgen_temp_t){memory, drop};
}

void mgen_release_temp(void* object) {
    mgen_release(object);
}

mgen_instance_t* mgen_pools[MGEN_POOLED_SIZE / 8 + 1];

void mgen_instance_reclaim(mgen_instance_t* instance) {
    mgen_instance_t** pool = instance->pool;
    if (pool) {
        instance->next = *pool;
        *pool = instance;
    } else {
        free(instance);
    }
}

// Works through a list: freeing a long chain of instances by recursion would overflow the C stack.
void mgen_instance_free(mgen_instance_t* instance) {
    static mgen_instance_t* dead;
    static bool draining;
    instance->next = dead;
    dead = instance;
    if (draining) return;
    draining = true;
    while ((instance = dead)) {
        dead = instance->next;
        instance->destroy(instance);
        mgen_instance_reclaim(instance);
    }
    draining = false;
}

// The exception being handled. It outlives its frame, which a throw has popped.
static multigen_error_t mgen_current_type = MGEN_OK;
static int mgen_current_exact = 0;
static char* mgen_current_message = NULL;

static const void** shown;
static size_t shown_count, shown_capacity;

int multigen_repr_enter(const void* object) {
    for (size_t i = 0; i < shown_count; i++) {
        if (shown[i] == object) return 0;
    }
    if (shown_count == shown_capacity) {
        shown_capacity = shown_capacity ? 2 * shown_capacity : 16;
        shown = realloc(shown, shown_capacity * sizeof *shown);
        if (!shown) abort();
    }
    shown[shown_count++] = object;
    return 1;
}

void multigen_repr_leave(void) {
    shown_count--;
}

void mgen_try_push(mgen_try_t* frame) {
    frame->outer = mgen_tries;
    frame->depth = mgen_calls.depth;
    frame->temps = mgen_temps.count;
    frame->owners = mgen_owners;
    frame->shown = shown_count;
    mgen_tries = frame;
}

void mgen_try_pop(void) {
    mgen_tries = mgen_tries->outer;
}

struct mgen_calls mgen_calls = {0, 1000};
uintptr_t mgen_stack_end = 0;

void mgen_too_deep(void) {
    if (mgen_calls.depth <= mgen_calls.limit) mgen_unsupported("the recursion needs more than the 1 GB of stack it has here");
    mgen_raise(MGEN_ERROR_RECURSION, "maximum recursion depth exceeded");
    abort();  // Not reached.
}

void mgen_setrecursionlimit(long long limit) {
    if (limit < 1) mgen_raise(MGEN_ERROR_VALUE, "recursion limit must be greater or equal than 1");
    if (limit > INT32_MAX) mgen_throw(MGEN_ERROR_GENERIC, "Python int too large to convert to C int");
    if (limit <= mgen_calls.depth) mgen_throw(MGEN_ERROR_RECURSION, "cannot set the recursion limit below the depth");
    mgen_calls.limit = limit;
}

long long mgen_getrecursionlimit(void) {
    return mgen_calls.limit;
}

#ifdef _WIN32
int mgen_run_deep(int (*start)(int, char**), int argc, char** argv) {
    return start(argc, argv);
}
#else
#define MGEN_DEEP_STACK ((size_t)1 << 30)
#define MGEN_STACK_LEFT ((size_t)256 << 10)  // For the runtime's functions, which do not check.

static struct {
    int (*start)(int, char**);
    char** argv;
    size_t stack;
    int argc, status;
} deep;

static void* run_deep(void* unused) {
    mgen_stack_end = (uintptr_t)__builtin_frame_address(0) - deep.stack + MGEN_STACK_LEFT;
    deep.status = deep.start(deep.argc, deep.argv);
    return unused;
}

int mgen_run_deep(int (*start)(int, char**), int argc, char** argv) {
    pthread_attr_t attributes;
    pthread_t thread;
    deep.start = start;
    deep.argc = argc;
    deep.argv = argv;
    if (pthread_attr_init(&attributes)) abort();
    for (deep.stack = MGEN_DEEP_STACK; deep.stack > 4 * MGEN_STACK_LEFT; deep.stack /= 2) {
        if (pthread_attr_setstacksize(&attributes, deep.stack)) continue;
        if (pthread_create(&thread, &attributes, run_deep, NULL)) continue;
        pthread_join(thread, NULL);
        return deep.status;
    }
    mgen_unsupported("there is no memory for the program's stack");
}
#endif

static void* mgen_current_object = NULL;
const char* const* mgen_user_exceptions = NULL;

#define MGEN_EXIT_SHOWN 512  // An uncaught SystemExit shows its text and ends with status 1.

static void throw_object(multigen_error_t type, const char* message, int exact, void* object) {
    if (!mgen_tries && type == MGEN_ERROR_EXIT) {
        fflush(stdout);
        if (exact == MGEN_EXIT_SHOWN) fprintf(stderr, "%s\n", message);
        exit(exact == MGEN_EXIT_SHOWN ? 1 : exact - 1);
    }
    if (!mgen_tries) {
        // No try block active: report and exit 1 like CPython. exit() flushes stdout; abort() lost it.
        fprintf(stderr, "Unhandled exception: %s: %s\n",
                multigen_error_name(type), message ? message : "");
        exit(1);
    }
    mgen_current_type = type;
    mgen_current_exact = exact;
    if (message != mgen_current_message) {
        // Copied first: the message may be a temporary that is released below.
        char* copy = strdup(message ? message : "");
        if (!copy) abort();
        free(mgen_current_message);
        mgen_current_message = copy;
    }
    if (object != mgen_current_object) {
        void* old = mgen_current_object;
        mgen_current_object = mgen_retain(object);
        mgen_release(old);
    }
    mgen_try_t* frame = mgen_tries;
    // The functions being left are still on the stack, so their locals can be dropped.
    shown_count = frame->shown;
    while (mgen_owners != frame->owners) {
        mgen_owner_t* owner = mgen_owners;
        mgen_owners = owner->outer;
        owner->drop(owner->object);
    }
    mgen_temps_release(frame->temps);
    mgen_calls.depth = frame->depth;
    mgen_try_pop();
    MGEN_LONGJMP(frame->env);
}

static void throw_message(multigen_error_t type, const char* message, int exact) {
    throw_object(type, message, exact, NULL);
}

void mgen_raise_object(multigen_error_t type, const char* message, void* object) {
    throw_object(type, message, 1, object);
}

void mgen_exit_status(long long status, int is_bool) {
    char text[32];
    snprintf(text, sizeof text, "%lld", status);
    throw_object(MGEN_ERROR_EXIT, is_bool ? (status ? "True" : "False") : text, 1 + (int)(status & 255), NULL);
    abort();  // Not reached.
}

void mgen_exit_text(const char* text, int status) {
    throw_object(MGEN_ERROR_EXIT, text, status ? MGEN_EXIT_SHOWN : 1, NULL);
    abort();  // Not reached.
}

void* mgen_caught_object(void) {
    return mgen_retain(mgen_current_object);
}

void mgen_throw(multigen_error_t type, const char* message) {
    throw_message(type, message, 0);
}

void mgen_unbound(const char* name, int kind) {
    static const char* const texts[] = {
        "cannot access local variable '%s' where it is not associated with a value",
        "cannot access free variable '%s' where it is not associated with a value in enclosing scope",
        "name '%s' is not defined",
    };
    char message[512];
    snprintf(message, sizeof message, texts[kind], name);
    mgen_raise(kind == 0 ? MGEN_ERROR_UNBOUND_LOCAL : MGEN_ERROR_NAME, message);
}

void mgen_raise(multigen_error_t type, const char* message) {
    throw_message(type, message, 1);
}

void mgen_raise_none(const char* attribute) {
    char message[256];
    snprintf(message, sizeof message, "'NoneType' object has no attribute '%s'", attribute);
    mgen_raise(MGEN_ERROR_ATTRIBUTE, message);
}

void mgen_raise_again(const mgen_caught_t* caught) {
    throw_object(caught->type, caught->message, caught->exact, caught->object);
}

multigen_error_t mgen_current_exception_type(void) {
    return mgen_current_type;
}

const char* mgen_current_exception_message(void) {
    return mgen_current_message ? mgen_current_message : "";
}

_Noreturn void mgen_overflow(const char* message) {
    fflush(stdout);
    fprintf(stderr, "OverflowError: %s\n", message);
    exit(1);
}

_Noreturn void mgen_unsupported(const char* message) {
    fflush(stdout);
    fprintf(stderr, "multigen: %s\n", message);
    exit(1);
}

mgen_caught_t mgen_catch_current(void) {
    mgen_caught_t caught = {mgen_current_type, mgen_current_exact, strdup(mgen_current_exception_message()),
                            mgen_retain(mgen_current_object)};
    if (!caught.message) abort();
    return caught;
}

void mgen_caught_drop(void* caught) {
    free(((mgen_caught_t*)caught)->message);
    mgen_release(((mgen_caught_t*)caught)->object);
}

char* mgen_caught_text(const mgen_caught_t* caught) {
    if (!caught->exact) {
        fflush(stdout);
        fprintf(stderr, "multigen: the program reads the text of a %s, which may differ from CPython's: %s\n",
                multigen_error_name(caught->type), caught->message);
        exit(1);
    }
    return caught->message;
}

void mgen_rethrow(void) {
    if (mgen_current_type == MGEN_OK) {
        mgen_throw(MGEN_ERROR_RUNTIME, "No active exception to reraise");
    }
    throw_object(mgen_current_type, mgen_current_message, mgen_current_exact, mgen_current_object);
}
