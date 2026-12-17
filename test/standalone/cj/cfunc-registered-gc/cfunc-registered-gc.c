#include <stdint.h>

int64_t callGcCallback(int64_t (*callback)(int64_t), int64_t seed)
{
    return callback(seed);
}
