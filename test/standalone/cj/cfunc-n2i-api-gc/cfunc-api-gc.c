#include <dlfcn.h>
#include <stdatomic.h>
#include <stdint.h>
#include <stdio.h>

#ifdef __APPLE__
#define ENGINE_LIBRARY "libcbcengine.dylib"
#else
#define ENGINE_LIBRARY "libcbcengine.so"
#endif

typedef struct FunctionHandle FunctionHandle;
typedef void* ArgsBuffer;

typedef struct {
    void* code;
    FunctionHandle* fuh;
} CbcFunction;

typedef int (*QueryFunction)(CbcFunction*, const char*, const char*, int);
typedef int64_t (*CallN2I)(FunctionHandle*, ArgsBuffer, size_t, size_t);

static QueryFunction queryFunction;
static CallN2I callN2I;

// Wrapper for gcCallback from Cangjie.
// It'll be automatically generated for each CBC @C function by cbc-compiler.
static int64_t gcCallbackWrapper(int64_t seed)
{
    static _Atomic(FunctionHandle*) cachedFuh = NULL;
    FunctionHandle* fuh = atomic_load(&cachedFuh);
    if (fuh == NULL) {
        CbcFunction callback = {0};
        int status = queryFunction(&callback, "$P$default", "gcCallback", 0);
        if (status != 0 || callback.fuh == NULL) {
            fprintf(stderr, "gcCallback query failed: status=%d\n", status);
            return 0;
        }
        fuh = callback.fuh;
        atomic_store(&cachedFuh, fuh);
    }

    int64_t buffer[] = {seed};
    return callN2I(fuh, buffer, 1, 0);
}

int64_t callGcCallback(int64_t seed)
{
    // Let's pretend this is a callback from Cangjie, obtained by lea.cfunc.
    int64_t (*callback)(int64_t) = gcCallbackWrapper;

    void* engine = dlopen(ENGINE_LIBRARY, RTLD_NOW | RTLD_LOCAL);
    if (engine == NULL) {
        fprintf(stderr, "dlopen cbcengine failed: %s\n", dlerror());
        return 0;
    }
    queryFunction = (QueryFunction)dlsym(engine, "engine_query_function");
    callN2I = (CallN2I)dlsym(engine, "engine_call_n2i");
    if (queryFunction == NULL || callN2I == NULL) {
        fprintf(stderr, "engine callback symbols not found: %s\n", dlerror());
        dlclose(engine);
        return 0;
    }

    int64_t result = callback(seed);
    dlclose(engine);
    return result;
}
