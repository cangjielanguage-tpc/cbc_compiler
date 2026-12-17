#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>

typedef struct {
    int64_t a, b, c, d;
} BigArgs;

typedef struct {
    int64_t a, b;
} SmallArgs;

int32_t callSimpleCallback(int64_t (*callback)(int64_t, int64_t))
{
    int64_t result = callback(-40, 2);
    printf("C: wrapper returned %" PRId64 "\n", result);
    return result != -42;
}

int32_t callBigCallback(int64_t (*bigCallback)(BigArgs, int64_t))
{
    BigArgs big = {11, -22, 33, -44};
    int64_t bigResult = bigCallback(big, 7);
    printf("C: big struct returned %" PRId64 "\n", bigResult);
    return bigResult != -103 || big.a != 11 || big.b != -22 || big.c != 33 || big.d != -44;
}

int32_t callSmallCallback(int64_t (*smallCallback)(SmallArgs, int64_t))
{
    SmallArgs small = {11, -22};
    int64_t smallResult = smallCallback(small, 7);
    printf("C: small struct returned %" PRId64 "\n", smallResult);
    return smallResult != -26 || small.a != 11 || small.b != -22;
}

int32_t callStackCallback(
    int64_t (*stackCallback)(int64_t, int64_t, int64_t, int64_t, int64_t,
                             int64_t, int64_t, int64_t, int64_t, int64_t))
{
    int64_t stackResult = stackCallback(1, 2, 3, 4, 5, 6, 7, 8, 9, 10);
    printf("C: stack args returned %" PRId64 "\n", stackResult);
    return stackResult != 385;
}

int32_t callSmallReturnCallback(SmallArgs (*smallReturnCallback)(int64_t, int64_t))
{
    SmallArgs smallReturn = smallReturnCallback(11, -22);
    printf("C: small return %" PRId64 ", %" PRId64 "\n", smallReturn.a, smallReturn.b);
    return smallReturn.a != 12 || smallReturn.b != -24;
}

int32_t callBigReturnCallback(BigArgs (*bigReturnCallback)(int64_t, int64_t))
{
    BigArgs bigReturn = bigReturnCallback(11, -22);
    printf("C: big return %" PRId64 ", %" PRId64 ", %" PRId64 ", %" PRId64 "\n",
           bigReturn.a, bigReturn.b, bigReturn.c, bigReturn.d);
    return bigReturn.a != 11 || bigReturn.b != -22 || bigReturn.c != -11 || bigReturn.d != 33;
}

int32_t callFloat32Callback(float (*float32Callback)(float, float))
{
    float float32Result = float32Callback(1.5f, -2.25f);
    printf("C: Float32 returned %.2f\n", (double)float32Result);
    return float32Result != 6.0f;
}

int32_t callMixedCallback(double (*mixedCallback)(int64_t, double, int64_t, double))
{
    double mixedResult = mixedCallback(11, 1.5, -22, -2.25);
    printf("C: mixed args returned %.2f\n", mixedResult);
    return mixedResult != -39.0;
}

int32_t callFloatIntCallback(int64_t (*floatIntCallback)(double, double))
{
    int64_t floatIntResult = floatIntCallback(12.5, 3.25);
    printf("C: float args integer return %" PRId64 "\n", floatIntResult);
    return floatIntResult != 9;
}

int32_t callFloatReturnCallback(double (*floatReturnCallback)(void))
{
    double floatReturn = floatReturnCallback();
    printf("C: no args float return %.2f\n", floatReturn);
    return floatReturn != -3.25;
}

int32_t callMixedStackCallback(
    double (*mixedStackCallback)(int64_t, int64_t, int64_t, int64_t, int64_t, int64_t, int64_t, int64_t,
                                 double, double, double, double, double, double, double, double, double, double))
{
    double mixedStackResult = mixedStackCallback(1, 2, 3, 4, 5, 6, 7, 8,
                                                0.5, 1.5, 2.5, 3.5, 4.5, 5.5, 6.5, 7.5, 8.5, 9.5);
    printf("C: mixed stack args returned %.2f\n", mixedStackResult);
    return mixedStackResult != 561.5;
}
