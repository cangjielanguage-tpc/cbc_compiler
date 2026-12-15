#include <dlfcn.h>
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

// Wrapper for throwingCallback from Cangjie.
// It'll be automatically generated for each CBC @C function by cbc-compiler.
static int64_t throwingCallbackWrapper(void)
{
    CbcFunction callback = {0};
    int status = queryFunction(&callback, "$P$default", "throwingCallback", 0);
    if (status != 0 || callback.fuh == NULL) {
        fprintf(stderr, "throwingCallback query failed: status=%d\n", status);
        return 0;
    }
    return callN2I(callback.fuh, NULL, 0, 0);
}

int64_t callThrowingCallback(void)
{
    // Let's pretend this is a callback from Cangjie, obtained by lea.cfunc.
    int64_t (*callback)(void) = throwingCallbackWrapper;

    printf("C: calling throwing wrapper\n");
    void* engine = dlopen(ENGINE_LIBRARY, RTLD_NOW | RTLD_LOCAL);
    if (engine == NULL) {
        fprintf(stderr, "dlopen cbcengine failed: %s\n", dlerror());
        return 0;
    }
    queryFunction = (QueryFunction)dlsym(engine, "engine_query_function");
    callN2I = (CallN2I)dlsym(engine, "engine_call_n2i");
    if (queryFunction == NULL || callN2I == NULL) {
        fprintf(stderr, "engine callback symbols not found: %s\n", dlerror());
        return 0;
    }

    callback();
    printf("C: callback returned with pending exception\n");
    dlclose(engine);
    printf("C: returning from foreign function\n");
    return 123;
}
