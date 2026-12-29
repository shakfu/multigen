/**
 * MultiGen Runtime Library - Error Handling
 *
 * Provides error handling and reporting utilities for generated C code.
 * This module handles runtime errors in a consistent, Python-like manner.
 */

#ifndef MGEN_ERROR_HANDLING_H
#define MGEN_ERROR_HANDLING_H

#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <errno.h>
#include <setjmp.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

// Error codes matching common Python exceptions
typedef enum {
    MGEN_OK = 0,
    MGEN_ERROR_GENERIC = 1,
    MGEN_ERROR_MEMORY = 2,          // MemoryError
    MGEN_ERROR_INDEX = 3,           // IndexError
    MGEN_ERROR_KEY = 4,             // KeyError
    MGEN_ERROR_VALUE = 5,           // ValueError
    MGEN_ERROR_TYPE = 6,            // TypeError
    MGEN_ERROR_IO = 7,              // IOError/OSError
    MGEN_ERROR_FILE_NOT_FOUND = 8, // FileNotFoundError
    MGEN_ERROR_PERMISSION = 9,      // PermissionError
    MGEN_ERROR_RUNTIME = 10,        // RuntimeError
    MGEN_ERROR_ZERO_DIVISION = 11,  // ZeroDivisionError
    MGEN_ERROR_ATTRIBUTE = 12,      // AttributeError: a field or method of None
    MGEN_ERROR_NOT_IMPLEMENTED = 13, // NotImplementedError, a RuntimeError
    MGEN_ERROR_EXIT = 14,           // SystemExit, which `except Exception` does not catch
    MGEN_ERROR_ASSERTION = 15,      // AssertionError
    MGEN_ERROR_EOF = 16,            // EOFError
    MGEN_ERROR_NAME = 17,           // NameError
    MGEN_ERROR_UNBOUND_LOCAL = 18,  // UnboundLocalError, a NameError
    MGEN_ERROR_RECURSION = 19,      // RecursionError, a RuntimeError
    MGEN_ERROR_USER = 100           // The program's own exception classes start here.
} multigen_error_t;

// Error context structure
typedef struct {
    multigen_error_t code;
    char message[512];
    const char* file;
    int line;
    const char* function;
} multigen_error_context_t;

// Global error context (thread-local in multi-threaded environments)
extern multigen_error_context_t multigen_last_error;

/**
 * Set error with detailed context information
 */
void multigen_set_error(multigen_error_t code, const char* message,
                   const char* file, int line, const char* function);

/**
 * Set error with formatted message
 */
void multigen_set_error_fmt(multigen_error_t code, const char* file, int line,
                       const char* function, const char* format, ...);

/**
 * Get the last error code
 */
multigen_error_t multigen_get_last_error(void);

/**
 * Get the last error message
 */
const char* multigen_get_last_error_message(void);

/**
 * Clear the last error
 */
void multigen_clear_error(void);

/**
 * Check if there's a pending error
 */
int multigen_has_error(void);

/**
 * Print error information to stderr
 */
void multigen_print_error(void);

/**
 * Convert system errno to MultiGen error code
 */
multigen_error_t multigen_errno_to_error(int errno_val);

/**
 * Get error name as string
 */
const char* multigen_error_name(multigen_error_t code);

// Convenience macros for error handling
#define MGEN_SET_ERROR(code, msg) \
    multigen_set_error((code), (msg), __FILE__, __LINE__, __func__)

#define MGEN_SET_ERROR_FMT(code, fmt, ...) \
    multigen_set_error_fmt((code), __FILE__, __LINE__, __func__, (fmt), ##__VA_ARGS__)

#define MGEN_RETURN_IF_ERROR(expr) \
    do { \
        if ((expr) != MGEN_OK) { \
            return multigen_get_last_error(); \
        } \
    } while(0)

#define MGEN_CHECK_NULL(ptr, msg) \
    do { \
        if ((ptr) == NULL) { \
            MGEN_SET_ERROR(MGEN_ERROR_MEMORY, (msg)); \
            return MGEN_ERROR_MEMORY; \
        } \
    } while(0)

#define MGEN_CHECK_BOUNDS(index, size, msg) \
    do { \
        if ((index) < 0 || (index) >= (size)) { \
            MGEN_SET_ERROR_FMT(MGEN_ERROR_INDEX, "%s: index %d out of bounds [0, %d)", \
                               (msg), (index), (size)); \
            return MGEN_ERROR_INDEX; \
        } \
    } while(0)

// Exception handling using setjmp/longjmp

// Without the signal mask: macOS saves it for a plain setjmp, with two system calls for each try.
#ifdef _WIN32
typedef jmp_buf mgen_jmp_buf;
#define MGEN_SETJMP(env) setjmp(env)
#define MGEN_LONGJMP(env) longjmp(env, 1)
#else
typedef sigjmp_buf mgen_jmp_buf;
#define MGEN_SETJMP(env) sigsetjmp(env, 0)
#define MGEN_LONGJMP(env) siglongjmp(env, 1)
#endif

// One active try block, a local of the function that has it. A throw pops its frame before jumping, so a raise
// inside a handler reaches the enclosing try and not the handler's own.
typedef struct mgen_try {
    mgen_jmp_buf env;
    struct mgen_try* outer;
    long long depth;  // Of the calls, for the recursion limit.
    size_t temps;  // What the try block had made and owned when it began; a throw drops the rest.
    struct mgen_owner* owners;
    size_t shown;  // How many instances repr() was in the middle of.
} mgen_try_t;

// Strings and containers the running statement made and has not freed; see multigen_scope.h.
typedef struct {
    void* memory;
    void (*drop)(void*);  // Frees what a container holds; mgen_release_temp for an instance; NULL for a string.
} mgen_temp_t;

typedef struct {
    mgen_temp_t* items;
    size_t count, capacity;
} mgen_temps_t;

extern mgen_temps_t mgen_temps;
void mgen_temps_add(void* memory, void (*drop)(void*));

// A class instance starts with this header. Each local, field and element that holds the instance is one reference.
typedef struct mgen_instance {
    union {
        long long refs;
        struct mgen_instance* next;  // Once dead, the next instance to free.
    };
    union {
        void (*destroy)(void*);  // Frees what the fields hold, and calls mgen_destroyed.
        struct mgen_instance** pool;  // Once destroyed, where its memory goes; NULL for free().
    };
} mgen_instance_t;

void mgen_instance_free(mgen_instance_t* instance);
void mgen_instance_reclaim(mgen_instance_t* instance);  // Takes back the memory of a destroyed object.

// Dead objects, one list for each size. The next object of that size reuses the memory.
#if defined(__SANITIZE_ADDRESS__)
#define MGEN_POOLED_SIZE 0  // Reuse would hide a read of a freed object.
#elif defined(__has_feature)
#if __has_feature(address_sanitizer)
#define MGEN_POOLED_SIZE 0
#endif
#endif
#ifndef MGEN_POOLED_SIZE
#define MGEN_POOLED_SIZE 256  // Larger objects go to free().
#endif
extern mgen_instance_t* mgen_pools[MGEN_POOLED_SIZE / 8 + 1];

// The pool for objects of this size. Each size is a multiple of 8, as they start with a pointer.
static inline mgen_instance_t** mgen_pool_of(size_t size) {
    return size <= MGEN_POOLED_SIZE ? &mgen_pools[size / 8] : NULL;
}

// Ends each `destroy`: only it knows the size.
static inline void mgen_destroyed(void* object, size_t size) {
    ((mgen_instance_t*)object)->pool = mgen_pool_of(size);
}
void mgen_release_temp(void* object);  // mgen_release, with one address in every C file.

static inline void* mgen_retain(void* object) {
    if (object) ((mgen_instance_t*)object)->refs++;
    return object;
}

static inline void mgen_release(void* object) {
    mgen_instance_t* instance = (mgen_instance_t*)object;
    if (instance && --instance->refs == 0) mgen_instance_free(instance);
}

// Releases the instance a local or a list element holds, given the address of the pointer to it.
static inline void mgen_release_slot(void* slot) {
    void* object;
    memcpy(&object, slot, sizeof object);
    mgen_release(object);
}

static inline void mgen_temps_release(size_t mark) {
    while (mgen_temps.count > mark) {
        mgen_temp_t temp = mgen_temps.items[--mgen_temps.count];
        if (temp.drop) temp.drop(temp.memory);
        if (temp.drop != mgen_release_temp) free(temp.memory);
    }
}

// A local that owns heap memory. The nodes live on the C stack, innermost first.
typedef struct mgen_owner {
    void* object;
    void (*drop)(void*);
    struct mgen_owner* outer;
} mgen_owner_t;

extern mgen_owner_t* mgen_owners;

// The try blocks that are active, innermost first
extern mgen_try_t* mgen_tries;

/**
 * Begin a try block
 */
void mgen_try_push(mgen_try_t* frame);

// Calls on the stack, of those that call_depth.py counts, and Python's limit for them.
extern struct mgen_calls {
    long long depth, limit;
} mgen_calls;
extern uintptr_t mgen_stack_end;  // Where mgen_run_deep() stops the program.

__attribute__((cold)) _Noreturn void mgen_too_deep(void);

static inline long long mgen_call_enter(long long count) {
    long long depth = mgen_calls.depth;
    mgen_calls.depth = depth + count;
    if (__builtin_expect(depth + count > mgen_calls.limit, 0)) mgen_too_deep();
    return depth;
}

// Stores the depth the function began with: subtracting would make each call wait for the one before it.
static inline void mgen_call_leave(const long long* depth) {
    mgen_calls.depth = *depth;
}

#define MGEN_CALL(count) \
    __attribute__((cleanup(mgen_call_leave))) const long long __mgen_call = mgen_call_enter(count)

// For a program that sets its limit, whose stack may end first.
#define MGEN_DEEP_CALL(count) \
    MGEN_CALL(count); \
    if (__builtin_expect((uintptr_t)__builtin_frame_address(0) < mgen_stack_end, 0)) mgen_too_deep()

/**
 * Run main() on a stack of up to 1 GB
 */
int mgen_run_deep(int (*start)(int, char**), int argc, char** argv);

void mgen_setrecursionlimit(long long limit);
long long mgen_getrecursionlimit(void);

/**
 * Start the repr() of an instance; 0 if it is already running, as in a cycle, which Python shows as "...".
 */
int multigen_repr_enter(const void* object);
void multigen_repr_leave(void);

/**
 * End the innermost try block
 */
void mgen_try_pop(void);

/**
 * Throw an exception whose message may differ from CPython's: a program that reads it stops.
 */
void mgen_throw(multigen_error_t type, const char* message);

/**
 * Throw an exception whose message is what str() of the Python exception returns.
 */
void mgen_raise(multigen_error_t type, const char* message);

/**
 * Raise for a variable without a value: 0 for a local one, 1 for one of an enclosing function, 2 for the module's.
 */
void mgen_unbound(const char* name, int kind);

static inline bool mgen_bound(bool bound, const char* name, int kind) {
    if (!bound) mgen_unbound(name, kind);
    return true;
}

// Names of the program's exception classes, in the order of their codes.
extern const char* const* mgen_user_exceptions;

/**
 * Throw an exception of a class of the program that has fields.
 */
void mgen_raise_object(multigen_error_t type, const char* message, void* object);

/* The object of the exception being handled, as a new reference. */
void* mgen_caught_object(void);

/**
 * Raise the AttributeError of reading a field or method of None.
 */
void mgen_raise_none(const char* attribute);

/**
 * Raise SystemExit for an int or bool. Uncaught, it ends the program with that status.
 */
_Noreturn void mgen_exit_status(long long status, int is_bool);

/**
 * Raise SystemExit for a str, shown on stderr if uncaught, with status 1. No value and None give status 0, not shown.
 */
_Noreturn void mgen_exit_text(const char* text, int status);

/**
 * Get current exception type (for catch blocks)
 */
multigen_error_t mgen_current_exception_type(void);

/**
 * Get current exception message (for catch blocks)
 */
const char* mgen_current_exception_message(void);

/**
 * Re-throw current exception
 */
void mgen_rethrow(void);

/* The exception a handler caught. A nested handler replaces the current one, so each handler keeps a copy. */
typedef struct {
    multigen_error_t type;
    int exact;  // The message is CPython's. For SystemExit, 1 + the status, or MGEN_EXIT_SHOWN.
    char* message;
    void* object;  // The instance, for a class of the program that has fields.
} mgen_caught_t;

mgen_caught_t mgen_catch_current(void);
void mgen_caught_drop(void* caught);

/* str(e) of a caught exception. Stops the program if the text is not CPython's. */
char* mgen_caught_text(const mgen_caught_t* caught);

/* A bare `raise` in the handler that caught it. */
void mgen_raise_again(const mgen_caught_t* caught);

/**
 * Stop the program: an int result needs more than 64 bits.
 * Python ints are unbounded, so no Python handler expects this; it cannot be caught.
 * Prints "OverflowError: <message>" and exits 1, as an uncaught Python exception does.
 */
__attribute__((cold)) _Noreturn void mgen_overflow(const char* message);

/**
 * Stop the program: a value C cannot represent, such as the complex result of (-8.0) ** 0.5.
 * Prints "multigen: <message>" and exits 1; it cannot be caught, for the reason given at mgen_overflow.
 */
__attribute__((cold)) _Noreturn void mgen_unsupported(const char* message);

// Takes an object's address so the compiler keeps it in memory, not registers.
// C leaves a non-volatile local changed after setjmp indeterminate after longjmp
// (C11 7.13.2.1p3); a struct cannot be volatile while passed to non-volatile APIs.
#define MGEN_ESCAPE(ptr) __asm__ volatile("" : : "r"(ptr) : "memory")

// Macros for try/catch syntax
#define MGEN_TRY \
    do { \
        mgen_try_t __mgen_try; \
        mgen_try_push(&__mgen_try); \
        if (MGEN_SETJMP(__mgen_try.env) == 0) {

#define MGEN_CATCH(exception_type) \
        } else if (mgen_current_exception_type() == (exception_type)) {

// One handler for several types: `except (A, B)`.
#define MGEN_CATCH_IF(condition) \
        } else if (condition) {

#define MGEN_CATCH_ALL \
        } else if (1) {

// No handler matched: propagate. Only the no-exception path still holds the frame.
#define MGEN_END_TRY \
        } else { \
            mgen_rethrow(); \
        } \
        if (mgen_tries == &__mgen_try) { \
            mgen_try_pop(); \
        } \
    } while(0)

#define MGEN_RAISE(exception_type, message) \
    mgen_raise((exception_type), (message))

// Map Python exception names to C error codes
#define MGEN_ZERO_DIVISION_ERROR MGEN_ERROR_ZERO_DIVISION
#define MGEN_VALUE_ERROR MGEN_ERROR_VALUE
#define MGEN_TYPE_ERROR MGEN_ERROR_TYPE
#define MGEN_KEY_ERROR MGEN_ERROR_KEY
#define MGEN_INDEX_ERROR MGEN_ERROR_INDEX
#define MGEN_RUNTIME_ERROR MGEN_ERROR_RUNTIME

#ifdef __cplusplus
}
#endif

#endif // MGEN_ERROR_HANDLING_H