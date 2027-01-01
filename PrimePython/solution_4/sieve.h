#ifndef SIEVE_H
#define SIEVE_H

#include <stdint.h>

#ifdef _WIN32
#define SIEVE_EXPORT __declspec(dllexport)
#else
#define SIEVE_EXPORT
#endif

SIEVE_EXPORT int32_t sieve_storage_bytes(int64_t limit);
SIEVE_EXPORT int sieve_run(int64_t limit, uint8_t *arr, int32_t byte_count);
SIEVE_EXPORT int64_t sieve_count(int64_t limit, const uint8_t *arr, int32_t byte_count);
SIEVE_EXPORT int sieve_is_prime(
    int64_t limit,
    const uint8_t *arr,
    int32_t byte_count,
    int64_t n
);
SIEVE_EXPORT int32_t sieve_primes(
    int64_t limit,
    const uint8_t *arr,
    int32_t byte_count,
    int64_t *out,
    int32_t out_len
);

#endif
