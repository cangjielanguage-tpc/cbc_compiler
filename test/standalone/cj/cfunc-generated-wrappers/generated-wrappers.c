#include <dlfcn.h>
#include <stdint.h>
#include <stdio.h>

#ifdef __APPLE__
#define WRAPPER_LIBRARY "./libgenerated-wrappers.wrappers.dylib"
#else
#define WRAPPER_LIBRARY "./libgenerated-wrappers.wrappers.so"
#endif

typedef struct { int64_t left, right; } Pair;
typedef float (*Mixed)(uint8_t, float);
typedef Pair (*SwapPair)(Pair);
typedef double (*Spilled)(int64_t, double, int64_t, double, int64_t, double, int64_t, double,
                          int64_t, double, int64_t, double, int64_t, double, int64_t, double,
                          int64_t, double, int64_t, double);
typedef void (*Mark)(void);

static void* lookup(void* library, const char* name)
{
    dlerror();
    void* symbol = dlsym(library, name);
    const char* error = dlerror();
    if (error != NULL) fprintf(stderr, "dlsym(%s): %s\n", name, error);
    return error == NULL ? symbol : NULL;
}

static int32_t checkCallbacks(void* library)
{
    Mixed mixed = (Mixed)lookup(library, "mixed");
    SwapPair swapPair = (SwapPair)lookup(library, "swapPair");
    Spilled spilled = (Spilled)lookup(library, "spilled");
    Mark mark = (Mark)lookup(library, "mark");
    if (!mixed || !swapPair || !spilled || !mark) return 1;

    if (mixed(250, 1.25f) != 252.5f || mixed(3, -0.75f) != 1.5f) {
        fprintf(stderr, "mixed: wrong result\n");
        return 1;
    }
    Pair p = swapPair((Pair){11, -4});
    if (p.left != -4 || p.right != 11) {
        fprintf(stderr, "swapPair: wrong result\n");
        return 1;
    }
    if (spilled(1, 0.5, 2, 1.5, 3, 2.5, 4, 3.5, 5, 4.5,
                6, 5.5, 7, 6.5, 8, 7.5, 9, 8.5, 10, 9.5) != 742.5) {
        fprintf(stderr, "spilled: wrong result\n");
        return 1;
    }
    mark();
    return 0;
}

int32_t runCallbacks(void)
{
    void* library = dlopen(WRAPPER_LIBRARY, RTLD_NOW | RTLD_LOCAL);
    if (library == NULL) {
        fprintf(stderr, "dlopen(%s): %s\n", WRAPPER_LIBRARY, dlerror());
        return 1;
    }
    int32_t status = checkCallbacks(library);
    dlclose(library);
    return status;
}
