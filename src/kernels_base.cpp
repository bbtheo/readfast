#include "common.h"
#if defined(__SSE2__)
#include <emmintrin.h>
#elif defined(__ARM_NEON) && defined(__aarch64__)
#include <arm_neon.h>
#endif
#define RF_NS base
#include "kernels.h"
namespace rf {
const Kernels kernels_base = {"baseline", base::count, base::index, base::index_odd, base::tally, base::unescape,
                              base::ints, base::dbls, base::i64s, base::times, base::bools, base::marks, base::tokens};
}
