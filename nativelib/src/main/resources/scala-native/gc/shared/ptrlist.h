#ifndef PTR_LIST_H
#define PTR_LIST_H

#include <stdlib.h>
#include <stdbool.h>

typedef struct {
    void **items;
    size_t count;
    size_t capacity;
} PtrList;

// Initialize the list with a starting capacity
static inline bool ptrlist_init(PtrList *list, size_t initial_capacity) {
    if (!list)
        return false;
    list->count = 0;
    list->capacity = initial_capacity > 0 ? initial_capacity : 4;
    list->items = (void **)malloc(sizeof(void *) * list->capacity);
    return list->items != NULL;
}

// Add a pointer to the end of the list (resizes automatically)
static inline bool ptrlist_add(PtrList *list, void *item) {
    if (!list)
        return false;

    if (list->count >= list->capacity) {
        size_t new_cap = list->capacity == 0 ? 4 : list->capacity * 2;
        void **new_items =
            (void **)realloc(list->items, sizeof(void *) * new_cap);
        if (!new_items)
            return false;

        list->items = new_items;
        list->capacity = new_cap;
    }

    list->items[list->count++] = item;
    return true;
}

// Lookup: Get pointer by index (returns NULL if out of bounds)
static inline void *ptrlist_get(const PtrList *list, size_t index) {
    if (!list || index >= list->count)
        return NULL;
    return list->items[index];
}

// Lookup: Find the index of a specific pointer (returns -1 if not found)
static inline ssize_t ptrlist_find(const PtrList *list, const void *item) {
    if (!list)
        return -1;
    for (size_t i = 0; i < list->count; i++) {
        if (list->items[i] == item) {
            return i;
        }
    }
    return -1;
}

// Delete by index (shifts remaining elements left to preserve order)
static inline bool ptrlist_delete_at(PtrList *list, size_t index) {
    if (!list || index >= list->count)
        return false;

    for (size_t i = index; i < list->count - 1; i++) {
        list->items[i] = list->items[i + 1];
    }
    list->count--;
    return true;
}

// Delete by pointer value (removes the first matching pointer)
static inline bool ptrlist_delete(PtrList *list, const void *item) {
    ssize_t index = ptrlist_find(list, item);
    if (index == -1)
        return false;
    return ptrlist_delete_at(list, (size_t)index);
}

// Free the internal list array (does NOT free the stored pointers themselves)
static inline void ptrlist_free(PtrList *list) {
    if (!list)
        return;
    free(list->items);
    list->items = NULL;
    list->count = 0;
    list->capacity = 0;
}

#endif
