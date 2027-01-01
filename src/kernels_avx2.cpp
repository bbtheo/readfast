#include "common.h"
#ifdef RF_HAVE_AVX2
#include <immintrin.h>
#if defined(__clang__)
#pragma clang attribute push(__attribute__((target("avx2,fma,bmi,bmi2,popcnt"))), apply_to = function)
#else
#pragma GCC push_options
#pragma GCC target("avx2,fma,bmi,bmi2,popcnt")
#endif
#define RF_NS avx2
#define RF_AVX2 1
#include "kernels.h"
#if defined(__clang__)
#pragma clang attribute pop
#else
#pragma GCC pop_options
#endif
namespace rf {
const Kernels kernels_avx2 = {"avx2", avx2::count, avx2::index, avx2::index_odd, avx2::tally, avx2::unescape,
                              avx2::ints, avx2::dbls, avx2::i64s, avx2::times, avx2::bools, avx2::marks, avx2::tokens};
}
#endif
