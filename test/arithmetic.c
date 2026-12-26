#include <math.h>
#include <stdint.h>
#include <string.h>

/* A number that is the same wherever the functions that the core uses, and sums of
 * products, give the same bits. */
uint64_t test_arithmetic(void);

uint64_t test_arithmetic(void)
{
    uint64_t hash = UINT64_C(0xcbf29ce484222325);
    for (int i = 1; i <= 20000; ++i) {
        volatile double given = i * 0.000731;
        double x = given;
        double values[] = {sin(x), cos(x), tan(x * 0.1), tanh(x), exp(-x), exp2(-x), log2(x), log10(x),
                           pow(10.0, -x), sqrt(x), x * 0.7310585 + x * x * 0.1};
        for (size_t v = 0; v < sizeof(values) / sizeof(*values); ++v) {
            uint64_t bits;
            memcpy(&bits, &values[v], sizeof(bits));
            hash = (hash ^ bits) * UINT64_C(0x100000001b3);
        }
    }
    return hash;
}
