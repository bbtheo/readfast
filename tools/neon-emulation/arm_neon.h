// The few NEON intrinsics used in src/kernels.h, in plain C++, following Arm's definitions.
// Lets tools/fuzz.cpp check the NEON code on x86:
//   g++ ... -U__SSE2__ -D__ARM_NEON -D__aarch64__ -funsigned-char -Itools/neon-emulation
#pragma once
#include <cstdint>
#include <cstring>
struct uint8x16_t { uint8_t b[16]; };
struct uint64x2_t { uint64_t d[2]; };
static inline uint8x16_t vld1q_u8(const uint8_t* p) { uint8x16_t r; memcpy(r.b, p, 16); return r; }
static inline uint8x16_t vdupq_n_u8(uint8_t c) { uint8x16_t r; memset(r.b, c, 16); return r; }
static inline uint8x16_t vandq_u8(uint8x16_t a, uint8x16_t b) {
  for (int i = 0; i < 16; i++) a.b[i] &= b.b[i];
  return a;
}
static inline uint8x16_t vorrq_u8(uint8x16_t a, uint8x16_t b) {
  for (int i = 0; i < 16; i++) a.b[i] |= b.b[i];
  return a;
}
static inline uint8x16_t vceqq_u8(uint8x16_t a, uint8x16_t b) {
  for (int i = 0; i < 16; i++) a.b[i] = a.b[i] == b.b[i] ? 0xff : 0;
  return a;
}
static inline uint8x16_t vpaddq_u8(uint8x16_t a, uint8x16_t b) {   // sums of neighbours: a first, then b
  uint8x16_t r;
  for (int i = 0; i < 8; i++) {
    r.b[i] = (uint8_t)(a.b[2 * i] + a.b[2 * i + 1]);
    r.b[8 + i] = (uint8_t)(b.b[2 * i] + b.b[2 * i + 1]);
  }
  return r;
}
static inline uint64x2_t vreinterpretq_u64_u8(uint8x16_t a) { uint64x2_t r; memcpy(r.d, a.b, 16); return r; }
static inline uint64_t vgetq_lane_u64(uint64x2_t a, int i) { return a.d[i]; }
