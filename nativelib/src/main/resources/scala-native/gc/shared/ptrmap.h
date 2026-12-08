#ifndef PTR_MAP_H
#define PTR_MAP_H

#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <stdbool.h>

typedef struct {
    void *key;
    void *value;
} PtrMapEntry;

typedef struct {
    PtrMapEntry *entries;
    size_t capacity; // Always a power of 2
    size_t count;
} PtrMap;

// SplitMix64-style finalizer to mix pointer bits well (especially low alignment
// bits)
static inline size_t hash_ptr(const void *ptr) {
    uintptr_t x = (uintptr_t)ptr;
    x ^= x >> 30;
    x *= 0xbf58476d1ce4e5b9ULL;
    x ^= x >> 27;
    x *= 0x94d049bb133111ebULL;
    x ^= x >> 31;
    return (size_t)x;
}

bool ptrmap_init(PtrMap *map, size_t initial_capacity) {
    // Round up to power of 2 (minimum 16)
    size_t cap = 16;
    while (cap < initial_capacity) {
        cap <<= 1;
    }

    // calloc zeroes memory, setting all keys to NULL (empty sentinel)
    map->entries = calloc(cap, sizeof(PtrMapEntry));
    if (!map->entries)
        return false;

    map->capacity = cap;
    map->count = 0;
    return true;
}

void ptrmap_free(PtrMap *map) {
    free(map->entries);
    map->entries = NULL;
    map->capacity = 0;
    map->count = 0;
}

static bool ptrmap_resize(PtrMap *map, size_t new_capacity) {
    PtrMapEntry *new_entries = calloc(new_capacity, sizeof(PtrMapEntry));
    if (!new_entries)
        return false;

    size_t mask = new_capacity - 1;
    for (size_t i = 0; i < map->capacity; i++) {
        void *key = map->entries[i].key;
        if (key != NULL) {
            size_t idx = hash_ptr(key) & mask;
            while (new_entries[idx].key != NULL) {
                idx = (idx + 1) & mask;
            }
            new_entries[idx] = map->entries[i];
        }
    }

    free(map->entries);
    map->entries = new_entries;
    map->capacity = new_capacity;
    return true;
}

// Note: key cannot be NULL (NULL is used as the empty slot sentinel)
bool ptrmap_insert(PtrMap *map, void *key, void *value) {
    if (!key)
        return false;

    // Grow when load factor exceeds 70%
    if ((map->count + 1) * 10 > map->capacity * 7) {
        if (!ptrmap_resize(map, map->capacity * 2)) {
            return false;
        }
    }

    size_t mask = map->capacity - 1;
    size_t idx = hash_ptr(key) & mask;

    while (map->entries[idx].key != NULL) {
        if (map->entries[idx].key == key) {
            // Key already exists; overwrite value
            map->entries[idx].value = value;
            return true;
        }
        idx = (idx + 1) & mask;
    }

    map->entries[idx].key = key;
    map->entries[idx].value = value;
    map->count++;
    return true;
}

// Returns true if found (writing result to *out_value), false otherwise
bool ptrmap_lookup(const PtrMap *map, const void *key, void **out_value) {
    if (!key || map->count == 0)
        return false;

    size_t mask = map->capacity - 1;
    size_t idx = hash_ptr(key) & mask;

    while (map->entries[idx].key != NULL) {
        if (map->entries[idx].key == key) {
            if (out_value)
                *out_value = map->entries[idx].value;
            return true;
        }
        idx = (idx + 1) & mask;
    }

    return false;
}

#endif
