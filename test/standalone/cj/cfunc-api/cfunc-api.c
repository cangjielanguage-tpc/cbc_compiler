#include <dlfcn.h>
#include <stdint.h>
#include <stdio.h>

typedef struct FunctionHandle FunctionHandle;

typedef struct {
    int64_t args[2];
} ArgsBuffer;

typedef struct {
    void* code;
    FunctionHandle* fuh;
} CbcFunction;

typedef int (*QueryFunction)(CbcFunction*, const char*, const char*, int);
typedef int64_t (*CallN2I)(FunctionHandle*, ArgsBuffer*);

int64_t callInterpretedCallback(void)
{
    void* engine = dlopen("libcbcengine.so", RTLD_NOW | RTLD_LOCAL);
    if (engine == NULL) {
        fprintf(stderr, "dlopen cbcengine failed: %s\n", dlerror());
        return 0;
    }

    QueryFunction query = (QueryFunction)dlsym(engine, "engine_query_function");
    if (query == NULL) {
        fprintf(stderr, "engine_query_function not found: %s\n", dlerror());
        dlclose(engine);
        return 0;
    }

    CallN2I call = (CallN2I)dlsym(engine, "engine_call_n2i");
    if (call == NULL) {
        fprintf(stderr, "engine_call_n2i not found: %s\n", dlerror());
        dlclose(engine);
        return 0;
    }

    CbcFunction callback = {0};
    int status = query(&callback, "$P$default", "cfuncN2iCallback", 0);
    if (status != 0 || callback.fuh == NULL) {
        fprintf(stderr, "callback query failed: status=%d\n", status);
        dlclose(engine);
        return 0;
    }

    ArgsBuffer buffer = {{-40, 2}};
    int64_t result = call(callback.fuh, &buffer);
    dlclose(engine);
    return result;
}
