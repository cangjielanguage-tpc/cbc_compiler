#include <dlfcn.h>
#include <inttypes.h>
#include <stdatomic.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#ifdef __APPLE__
#define ENGINE_LIBRARY "libcbcengine.dylib"
#else
#define ENGINE_LIBRARY "libcbcengine.so"
#endif

#if defined(__aarch64__) || defined(__arm64__)
#define IREG_ARGS_COUNT 8
#else
#define IREG_ARGS_COUNT 6
#endif

#define FREG_ARGS_COUNT 8

typedef struct FunctionHandle FunctionHandle;

typedef void* ArgsBuffer;

typedef struct {
    void* code;
    FunctionHandle* fuh;
} CbcFunction;

typedef int (*QueryFunction)(CbcFunction*, const char*, const char*, int);
typedef int64_t (*CallN2I)(FunctionHandle*, ArgsBuffer, size_t, size_t);
typedef float (*CallN2IFloat)(FunctionHandle*, ArgsBuffer, size_t, size_t);
typedef double (*CallN2IDouble)(FunctionHandle*, ArgsBuffer, size_t, size_t);

// Generated wrappers will call engine symbols directly. For now, resolve them from the engine library.
static QueryFunction queryFunction;
static CallN2I callN2I;
static CallN2IFloat callN2IFloat;
static CallN2IDouble callN2IDouble;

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
    return fuh == NULL ? 0 : callN2I(fuh, buffer, 2, 0);
}

// Wrapper for bigCallbackWrapper from Cangjie.
// It'll be automatically generated for each CBC @C function by cbc-compiler.
static int64_t bigCallbackWrapper(BigArgs value, int64_t marker)
{
    static _Atomic(FunctionHandle*) cachedFuh = NULL;
    FunctionHandle* fuh = queryCallback("bigCallback", &cachedFuh);
    // Big struct arrives in memory by C ABI. Cangjie ABI passes its address.
    uintptr_t buffer[] = {(uintptr_t)&value, (uintptr_t)marker};
    return fuh == NULL ? 0 : callN2I(fuh, buffer, 2, 0);
}

// Wrapper for smallCallbackWrapper from Cangjie.
// It'll be automatically generated for each CBC @C function by cbc-compiler.
static int64_t smallCallbackWrapper(SmallArgs value, int64_t marker)
{
    static _Atomic(FunctionHandle*) cachedFuh = NULL;
    FunctionHandle* fuh = queryCallback("smallCallback", &cachedFuh);
    // Small struct arrives by value in registers. Cangjie ABI still passes its address.
    uintptr_t buffer[] = {(uintptr_t)&value, (uintptr_t)marker};
    return fuh == NULL ? 0 : callN2I(fuh, buffer, 2, 0);
}

// Wrapper for stackCallbackWrapper from Cangjie.
// It'll be automatically generated for each CBC @C function by cbc-compiler.
static int64_t stackCallbackWrapper(int64_t a, int64_t b, int64_t c, int64_t d, int64_t e,
                                  int64_t f, int64_t g, int64_t h, int64_t i, int64_t j)
{
    static _Atomic(FunctionHandle*) cachedFuh = NULL;
    FunctionHandle* fuh = queryCallback("stackCallback", &cachedFuh);
    // Register slots go into interpreter registers, remaining slots are accessed through TR.
    int64_t buffer[] = {a, b, c, d, e, f, g, h, i, j};
    return fuh == NULL ? 0 : callN2I(fuh, buffer, IREG_ARGS_COUNT, 0);
}

// Wrapper for smallReturnCallbackWrapper from Cangjie.
// It'll be automatically generated for each CBC @C function by cbc-compiler.
static SmallArgs smallReturnCallbackWrapper(int64_t a, int64_t b)
{
    static _Atomic(FunctionHandle*) cachedFuh = NULL;
    FunctionHandle* fuh = queryCallback("smallReturnCallback", &cachedFuh);
    SmallArgs result = {0};
    // Cangjie ABI returns structs through hidden storage, even for small structs.
#if defined(__aarch64__) || defined(__arm64__)
    // AArch64 uses x8 (IR9) for the result pointer, without shifting arguments.
    uintptr_t buffer[] = {(uintptr_t)a, (uintptr_t)b, 0, 0, 0, 0, 0, 0, (uintptr_t)&result};
#else
    uintptr_t buffer[] = {(uintptr_t)&result, (uintptr_t)a, (uintptr_t)b};
#endif
    if (fuh != NULL) {
        callN2I(fuh, buffer, sizeof(buffer) / sizeof(buffer[0]), 0);
    }
    return result;
}

// Wrapper for bigReturnCallbackWrapper from Cangjie.
// It'll be automatically generated for each CBC @C function by cbc-compiler.
static BigArgs bigReturnCallbackWrapper(int64_t a, int64_t b)
{
    static _Atomic(FunctionHandle*) cachedFuh = NULL;
    FunctionHandle* fuh = queryCallback("bigReturnCallback", &cachedFuh);
    BigArgs result = {0};
#if defined(__aarch64__) || defined(__arm64__)
    uintptr_t buffer[] = {(uintptr_t)a, (uintptr_t)b, 0, 0, 0, 0, 0, 0, (uintptr_t)&result};
#else
    uintptr_t buffer[] = {(uintptr_t)&result, (uintptr_t)a, (uintptr_t)b};
#endif
    if (fuh != NULL) {
        callN2I(fuh, buffer, sizeof(buffer) / sizeof(buffer[0]), 0);
    }
    return result;
}

// Wrapper for float32CallbackWrapper from Cangjie.
// It'll be automatically generated for each CBC @C function by cbc-compiler.
static float float32CallbackWrapper(float a, float b)
{
    static _Atomic(FunctionHandle*) cachedFuh = NULL;
    FunctionHandle* fuh = queryCallback("float32Callback", &cachedFuh);
    // Float32 occupies the low 32 bits of each eight-byte register slot.
    uint64_t buffer[2] = {0};
    memcpy(&buffer[0], &a, sizeof(a));
    memcpy(&buffer[1], &b, sizeof(b));
    return fuh == NULL ? 0 : callN2IFloat(fuh, buffer, 0, 2);
}

// Wrapper for mixedCallbackWrapper from Cangjie.
// It'll be automatically generated for each CBC @C function by cbc-compiler.
static double mixedCallbackWrapper(int64_t a, double b, int64_t c, double d)
{
    static _Atomic(FunctionHandle*) cachedFuh = NULL;
    FunctionHandle* fuh = queryCallback("mixedCallback", &cachedFuh);
    // Register banks are packed separately, not in source argument order.
    uint64_t buffer[] = {(uint64_t)a, (uint64_t)c, 0, 0};
    memcpy(&buffer[2], &b, sizeof(b));
    memcpy(&buffer[3], &d, sizeof(d));
    return fuh == NULL ? 0 : callN2IDouble(fuh, buffer, 2, 2);
}

// Wrapper for floatIntCallbackWrapper from Cangjie.
// It'll be automatically generated for each CBC @C function by cbc-compiler.
static int64_t floatIntCallbackWrapper(double a, double b)
{
    static _Atomic(FunctionHandle*) cachedFuh = NULL;
    FunctionHandle* fuh = queryCallback("floatIntCallback", &cachedFuh);
    double buffer[] = {a, b};
    return fuh == NULL ? 0 : callN2I(fuh, buffer, 0, 2);
}

// Wrapper for floatReturnCallbackWrapper from Cangjie.
// It'll be automatically generated for each CBC @C function by cbc-compiler.
static double floatReturnCallbackWrapper(void)
{
    static _Atomic(FunctionHandle*) cachedFuh = NULL;
    FunctionHandle* fuh = queryCallback("floatReturnCallback", &cachedFuh);
    return fuh == NULL ? 0 : callN2IDouble(fuh, NULL, 0, 0);
}

// Wrapper for mixedStackCallbackWrapper from Cangjie.
// It'll be automatically generated for each CBC @C function by cbc-compiler.
static double mixedStackCallbackWrapper(
    int64_t a, int64_t b, int64_t c, int64_t d, int64_t e, int64_t f, int64_t g, int64_t h,
    double x0, double x1, double x2, double x3, double x4,
    double x5, double x6, double x7, double x8, double x9)
{
    static _Atomic(FunctionHandle*) cachedFuh = NULL;
    FunctionHandle* fuh = queryCallback("mixedStackCallback", &cachedFuh);
    uint64_t buffer[18] = {0};
    uint64_t integers[] = {(uint64_t)a, (uint64_t)b, (uint64_t)c, (uint64_t)d,
                           (uint64_t)e, (uint64_t)f, (uint64_t)g, (uint64_t)h};
    double floats[FREG_ARGS_COUNT] = {x0, x1, x2, x3, x4, x5, x6, x7};
    memcpy(buffer, integers, IREG_ARGS_COUNT * sizeof(uint64_t));
    memcpy(&buffer[IREG_ARGS_COUNT], floats, sizeof(floats));
    // Overflow arguments follow source order in the Cangjie ABI tail.
    memcpy(&buffer[IREG_ARGS_COUNT + FREG_ARGS_COUNT], &integers[IREG_ARGS_COUNT],
           (8 - IREG_ARGS_COUNT) * sizeof(uint64_t));
    memcpy(&buffer[8 + FREG_ARGS_COUNT], &x8, sizeof(x8));
    memcpy(&buffer[9 + FREG_ARGS_COUNT], &x9, sizeof(x9));
    return fuh == NULL ? 0 : callN2IDouble(fuh, buffer, IREG_ARGS_COUNT, FREG_ARGS_COUNT);
}

int64_t callInterpretedCallback(void)
{
    // Let's pretend those are callbacks from Cangjie, obtained by lea.cfunc.
    int64_t (*callback)(int64_t, int64_t) = simpleCallbackWrapper;
    int64_t (*bigCallback)(BigArgs, int64_t) = bigCallbackWrapper;
    int64_t (*smallCallback)(SmallArgs, int64_t) = smallCallbackWrapper;
    int64_t (*stackCallback)(int64_t, int64_t, int64_t, int64_t, int64_t, int64_t, int64_t, int64_t, int64_t, int64_t) = stackCallbackWrapper;
    SmallArgs (*smallReturnCallback)(int64_t, int64_t) = smallReturnCallbackWrapper;
    BigArgs (*bigReturnCallback)(int64_t, int64_t) = bigReturnCallbackWrapper;
    float (*float32Callback)(float, float) = float32CallbackWrapper;
    double (*mixedCallback)(int64_t, double, int64_t, double) = mixedCallbackWrapper;
    int64_t (*floatIntCallback)(double, double) = floatIntCallbackWrapper;
    double (*floatReturnCallback)(void) = floatReturnCallbackWrapper;
    double (*mixedStackCallback)(int64_t, int64_t, int64_t, int64_t, int64_t, int64_t, int64_t, int64_t,
        double, double, double, double, double, double, double, double, double, double) = mixedStackCallbackWrapper;

    printf("C: entered foreign function\n");
    void* engine = dlopen(ENGINE_LIBRARY, RTLD_NOW | RTLD_LOCAL);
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
        fprintf(stderr, "engine_call_n2i not found: %s\n", dlerror());
        dlclose(engine);
        return 0;
    }

    callN2IFloat = (CallN2IFloat)dlsym(engine, "engine_call_n2i");
    callN2IDouble = (CallN2IDouble)dlsym(engine, "engine_call_n2i");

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

    float float32Result = float32Callback(1.5f, -2.25f);
    printf("C: Float32 returned %.2f\n", (double)float32Result);

    double mixedResult = mixedCallback(11, 1.5, -22, -2.25);
    printf("C: mixed args returned %.2f\n", mixedResult);

    int64_t floatIntResult = floatIntCallback(12.5, 3.25);
    printf("C: float args integer return %" PRId64 "\n", floatIntResult);

    double floatReturn = floatReturnCallback();
    printf("C: no args float return %.2f\n", floatReturn);

    double mixedStackResult = mixedStackCallback(1, 2, 3, 4, 5, 6, 7, 8,
                                                0.5, 1.5, 2.5, 3.5, 4.5, 5.5, 6.5, 7.5, 8.5, 9.5);
    printf("C: mixed stack args returned %.2f\n", mixedStackResult);

    if (float32Result != 6.0f || mixedResult != -39.0 || floatIntResult != 9 ||
        floatReturn != -3.25 || mixedStackResult != 561.5 ||
        bigResult != -103 || smallResult != -26 || stackResult != 385 ||
        smallReturn.a != 12 || smallReturn.b != -24 ||
        bigReturn.a != 11 || bigReturn.b != -22 || bigReturn.c != -11 || bigReturn.d != 33 ||
        big.a != 11 || big.b != -22 || big.c != 33 || big.d != -44 ||
        small.a != 11 || small.b != -22) {
        result = 0;
    }
    dlclose(engine);
    return result;
}
