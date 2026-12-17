#include <stdint.h>
#include <stdio.h>

int64_t callThrowingCallback(int64_t (*callback)(void))
{
    printf("C: calling throwing wrapper\n");
    callback();
    printf("C: callback returned with pending exception\n");
    printf("C: returning from foreign function\n");
    return 123;
}
