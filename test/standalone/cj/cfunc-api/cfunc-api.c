#include <dlfcn.h>
#include <inttypes.h>
#include <stdatomic.h>
#include <stdint.h>
#include <stdio.h>

typedef struct FunctionHandle FunctionHandle;

typedef void* ArgsBuffer;

typedef struct {
    void* code;
    FunctionHandle* fuh;
} CbcFunction;

typedef int (*QueryFunction)(CbcFunction*, const char*, const char*, int);
typedef int64_t (*CallN2I)(FunctionHandle*, ArgsBuffer, size_t);

// Generated wrappers will call engine symbols directly. For now, resolve them from engine .so.
static QueryFunction queryFunction;
static CallN2I callN2I;

typedef struct {
    int64_t a, b, c, d;
} BigArgs;

typedef struct {
    int64_t a, b;
} SmallArgs;

// Query the CBC function handle once and reuse it on subsequent calls.
static FunctionHandle* queryCallback(const char* name, _Atomic(FunctionHandle*)* cache)
{
    FunctionHandle* fuh = atomic_load(cache);
    if (fuh == NULL) {
        CbcFunction callback = {0};
        int status = queryFunction(&callback, "$P$default", name, 0);
        if (status != 0 || callback.fuh == NULL) {
            fprintf(stderr, "%s query failed: status=%d\n", name, status);
            return NULL;
        }
        fuh = callback.fuh;
        atomic_store(cache, fuh);
    }
    return fuh;
}

// Wrapper for simpleCallback from Cangjie.
// It'll be automatically generated for each CBC @C function by cbc-compiler.
static int64_t simpleCallbackWrapper(int64_t a, int64_t b)
{
    // Wrapper receives C ABI arguments and places them into buffer by Cangjie ABI.
    int64_t buffer[] = {a, b};
    static _Atomic(FunctionHandle*) cachedFuh = NULL;
    FunctionHandle* fuh = queryCallback("simpleCallback", &cachedFuh);

    // N2I stub loads arguments from buffer and runs the interpreted function.
    return fuh == NULL ? 0 : callN2I(fuh, buffer, sizeof(buffer));
}

// Wrapper for bigCallbackWrapper from Cangjie.
// It'll be automatically generated for each CBC @C function by cbc-compiler.
static int64_t bigCallbackWrapper(BigArgs value, int64_t marker)
{
    static _Atomic(FunctionHandle*) cachedFuh = NULL;
    FunctionHandle* fuh = queryCallback("bigCallback", &cachedFuh);
    // Big struct arrives in memory by C ABI. Cangjie ABI passes its address.
    uintptr_t buffer[] = {(uintptr_t)&value, (uintptr_t)marker};
    return fuh == NULL ? 0 : callN2I(fuh, buffer, sizeof(buffer));
}

// Wrapper for smallCallbackWrapper from Cangjie.
// It'll be automatically generated for each CBC @C function by cbc-compiler.
static int64_t smallCallbackWrapper(SmallArgs value, int64_t marker)
{
    static _Atomic(FunctionHandle*) cachedFuh = NULL;
    FunctionHandle* fuh = queryCallback("smallCallback", &cachedFuh);
    // Small struct arrives by value in registers. Cangjie ABI still passes its address.
    uintptr_t buffer[] = {(uintptr_t)&value, (uintptr_t)marker};
    return fuh == NULL ? 0 : callN2I(fuh, buffer, sizeof(buffer));
}

// Wrapper for stackCallbackWrapper from Cangjie.
// It'll be automatically generated for each CBC @C function by cbc-compiler.
static int64_t stackCallbackWrapper(int64_t a, int64_t b, int64_t c, int64_t d, int64_t e,
                                  int64_t f, int64_t g, int64_t h, int64_t i, int64_t j)
{
    static _Atomic(FunctionHandle*) cachedFuh = NULL;
    FunctionHandle* fuh = queryCallback("stackCallback", &cachedFuh);
    // First six slots go into interpreter registers, remaining slots are accessed through TR.
    int64_t buffer[] = {a, b, c, d, e, f, g, h, i, j};
    return fuh == NULL ? 0 : callN2I(fuh, buffer, sizeof(buffer));
}

static SmallArgs smallReturnCallbackWrapper(int64_t a, int64_t b)
{
    static _Atomic(FunctionHandle*) cachedFuh = NULL;
    FunctionHandle* fuh = queryCallback("smallReturnCallback", &cachedFuh);
    SmallArgs result = {0};
    // Cangjie ABI returns structs through a hidden first argument, even for small structs.
    uintptr_t buffer[] = {(uintptr_t)&result, (uintptr_t)a, (uintptr_t)b};
    if (fuh != NULL) {
        callN2I(fuh, buffer, sizeof(buffer));
    }
    return result;
}

static BigArgs bigReturnCallbackWrapper(int64_t a, int64_t b)
{
    static _Atomic(FunctionHandle*) cachedFuh = NULL;
    FunctionHandle* fuh = queryCallback("bigReturnCallback", &cachedFuh);
    BigArgs result = {0};
    uintptr_t buffer[] = {(uintptr_t)&result, (uintptr_t)a, (uintptr_t)b};
    if (fuh != NULL) {
        callN2I(fuh, buffer, sizeof(buffer));
    }
    return result;
}

int64_t callInterpretedCallback(void)
{
    // Let's pretend this is a callback from Cangjie, obtained by lea.cfunc.
    int64_t (*callback)(int64_t, int64_t) = simpleCallbackWrapper;
    int64_t (*bigCallback)(BigArgs, int64_t) = bigCallbackWrapper;
    int64_t (*smallCallback)(SmallArgs, int64_t) = smallCallbackWrapper;
    int64_t (*stackCallback)(int64_t, int64_t, int64_t, int64_t, int64_t,
                            int64_t, int64_t, int64_t, int64_t, int64_t) = stackCallbackWrapper;
    SmallArgs (*smallReturnCallback)(int64_t, int64_t) = smallReturnCallbackWrapper;
    BigArgs (*bigReturnCallback)(int64_t, int64_t) = bigReturnCallbackWrapper;

    printf("C: entered foreign function\n");
    void* engine = dlopen("libcbcengine.so", RTLD_NOW | RTLD_LOCAL);
    if (engine == NULL) {
        fprintf(stderr, "dlopen cbcengine failed: %s\n", dlerror());
        return 0;
    }

    queryFunction = (QueryFunction)dlsym(engine, "engine_query_function");
    if (queryFunction == NULL) {
        fprintf(stderr, "engine_query_function not found: %s\n", dlerror());
        dlclose(engine);
        return 0;
    }

    callN2I = (CallN2I)dlsym(engine, "engine_call_n2i");
    if (callN2I == NULL) {
        fprintf(stderr, "engine_iregs_only_n2i_call not found: %s\n", dlerror());
        dlclose(engine);
        return 0;
    }

    printf("C: calling wrapper\n");

    // Callback is called by foreign code, execution is moved into corresponding wrapper.
    int64_t result = callback(-40, 2);
    printf("C: wrapper returned %" PRId64 "\n", result);

    BigArgs big = {11, -22, 33, -44};
    int64_t bigResult = bigCallback(big, 7);
    printf("C: big struct returned %" PRId64 "\n", bigResult);

    SmallArgs small = {11, -22};
    int64_t smallResult = smallCallback(small, 7);
    printf("C: small struct returned %" PRId64 "\n", smallResult);

    int64_t stackResult = stackCallback(1, 2, 3, 4, 5, 6, 7, 8, 9, 10);
    printf("C: stack args returned %" PRId64 "\n", stackResult);

    SmallArgs smallReturn = smallReturnCallback(11, -22);
    printf("C: small return %" PRId64 ", %" PRId64 "\n", smallReturn.a, smallReturn.b);

    BigArgs bigReturn = bigReturnCallback(11, -22);
    printf("C: big return %" PRId64 ", %" PRId64 ", %" PRId64 ", %" PRId64 "\n",
           bigReturn.a, bigReturn.b, bigReturn.c, bigReturn.d);

    if (bigResult != -103 || smallResult != -26 || stackResult != 385 ||
        smallReturn.a != 12 || smallReturn.b != -24 ||
        bigReturn.a != 11 || bigReturn.b != -22 || bigReturn.c != -11 || bigReturn.d != 33 ||
        big.a != 11 || big.b != -22 || big.c != 33 || big.d != -44 ||
        small.a != 11 || small.b != -22) {
        result = 0;
    }
    dlclose(engine);
    return result;
}
