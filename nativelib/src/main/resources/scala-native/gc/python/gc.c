
#if defined(SCALANATIVE_GC_PYTHON)

// sscanf and getEnv is deprecated in WinCRT, disable warnings
// These functions are not used directly, but are included in
// "shared/Parsing.h". The definition used to disable warnings needs to be
// placed before the first include of Windows.h, depending on the version of
// Windows runtime it might happen while preprocessing some of stdlib headers.
#define _CRT_SECURE_NO_WARNINGS

#include <Python.h>
#include <stdlib.h>
#include <stdio.h>
#include "shared/MemoryMap.h"
#include "shared/MemoryInfo.h"
#include "shared/Parsing.h"
#include "shared/ScalaNativeGC.h"
#include "shared/Log.h"
#include <assert.h>
#include "python/slots.h"
#include "shared/ptrmap.h"
#include "python/metrics.h"
#include "shared/ptrlist.h"

#if defined(__has_feature)
#if __has_feature(address_sanitizer)
#define GC_ASAN
#endif
#endif

void scalanative_addAllFields(PtrList *list, Object *self, int level) {
    // printf("Self: %p\n", self);
    if (list == NULL || self == NULL)
        return;

    Rtti *rtti = self->rtti;

    if (Object_IsArray(self)) {
        ArrayHeader *arr = (ArrayHeader *)self;
        Object **elements = (Object **)((char *)arr + sizeof(ArrayHeader));
        if (arr->stride != sizeof(void *)) {
            return;
        }

        for (int32_t i = 0; i < arr->length; i++) {
            if (elements[i] == NULL)
                continue;
            if (ptrlist_find(list, elements[i]) != -1)
                continue;
            ptrlist_add(list, elements[i]);

            for (int l = 0; l < level; l++) {
                printf("\t");
            }
            Py_ssize_t refcnt = Py_REFCNT(elements[i]);
            char *name = Rtti_name(elements[i]->rtti);
            printf("%s [%zu]\n", name, refcnt);
            free(name);

            scalanative_addAllFields(list, elements[i], level + 1);
        }

        return;
    }

    int32_t *offsets = rtti->refFieldOffsets;
    if (offsets != NULL) {
        for (size_t i = 0; offsets[i] != -1; i++) {
            Object **field = (Object **)((char *)self + offsets[i]);
            if (*field == NULL)
                continue;
            if (ptrlist_find(list, *field) != -1)
                continue;
            ptrlist_add(list, *field);

            Object *element = *field;
            for (int l = 0; l < level; l++) {
                printf("\t");
            }
            Py_ssize_t refcnt = Py_REFCNT(element);
            char *name = Rtti_name(element->rtti);
            printf("%s [%zu]\n", name, refcnt);
            free(name);

            scalanative_addAllFields(list, *field, level + 1);
        }
    }
}

PtrList scalanative_collectAllConstFields() {
    PtrList list = {.items = NULL, .capacity = 0, .count = 0};
    ptrlist_init(&list, 16);

    if (SN_CONST_OBJECTS.items != NULL) {
        for (ssize_t i = 0; i < SN_CONST_OBJECTS.count; i++) {
            Object *element = ptrlist_get(&SN_CONST_OBJECTS, i);
            Py_ssize_t refcnt = Py_REFCNT(element);
            char *name = Rtti_name(element->rtti);
            printf("%s [%zu]\n", name, refcnt);
            free(name);
            scalanative_addAllFields(&list, element, 1);
        }
    }

    return list;
}

void scalanative_printObjectList(PtrList *list, PtrList *exclude) {
    if (list == NULL || list->items == NULL)
        return;

    for (ssize_t i = 0; i < list->count; i++) {
        Object *element = ptrlist_get(list, i);
        if (element == NULL) {
            continue;
        }

        Py_ssize_t refcnt = Py_REFCNT(element);
        char *name = Rtti_name(element->rtti);

        if (exclude != NULL && ptrlist_find(exclude, element) != -1) {
            // printf("    CONST FIELD %s [%zu] at %p\n", name, refcnt,
            // element);
            continue;
        }

        if (Object_IsArray(element)) {
            ArrayHeader *arr = (ArrayHeader *)element;
            printf("    array %s [%zu] at %p (len = %d)", name, refcnt, element,
                   arr->length);

            if (!strcmp(name, "scala.scalanative.runtime.CharArray")) {
                char *content = charArrayToCString((CharArray *)arr);
                printf("\t\"%s\"", content);
                free(content);
            }

            printf("\n");
        } else {
            printf("    %s [%zu] at %p\n", name, refcnt, element);
        }
        free(name);
        fflush(stdout);
    }
}

__attribute__((used)) void _scalanative_printMetrics() {
    printf("Metrics:\n");
    printf("  Allocated objects: %zu\n", ALLOCATED_OBJECTS);
    printf("  Allocated non-const objects: %zu\n", ALLOCATED_NON_CONST_OBJECTS);
    printf("  Freed objects: %zu\n", FREED_OBJECTS);

    PtrList const_fields = scalanative_collectAllConstFields();

    if (SN_OBJECTS.items != NULL) {
        size_t count = SN_OBJECTS.count;
        for (ssize_t i = 0; i < SN_OBJECTS.count; i++) {
            Object *element = ptrlist_get(&SN_OBJECTS, i);

            if (ptrlist_find(&const_fields, element) != -1) {
                count--;
                continue;
            }
        }

        printf("  Leftovers (%zu) [%zu const fields]:\n", count,
               const_fields.count);
        scalanative_printObjectList(&SN_OBJECTS, &const_fields);

        printf("  Const fields (%zu):\n", const_fields.count);
        scalanative_printObjectList(&const_fields, NULL);

        //         for (ssize_t i = 0; i < SN_OBJECTS.count; i++) {
        //             Object *element = ptrlist_get(&SN_OBJECTS, i);
        //             Py_ssize_t refcnt = Py_REFCNT(element);
        //             char *name = Rtti_name(element->rtti);
        //
        //             if(ptrlist_find(&const_fields, element) != -1) {
        //                 // printf("    CONST FIELD %s [%zu] at %p\n", name,
        //                 refcnt, element); continue;
        //             }
        //
        //             if (Object_IsArray(element)) {
        //                 ArrayHeader *arr = (ArrayHeader *)element;
        //                 printf("    array %s [%zu] at %p (len = %d)", name,
        //                 refcnt,
        //                        element, arr->length);
        //
        //                 if (!strcmp(name,
        //                 "scala.scalanative.runtime.CharArray")) {
        //                     char *content = charArrayToCString((CharArray
        //                     *)arr); printf("\t\"%s\"", content);
        //                     free(content);
        //                 }
        //
        //                 printf("\n");
        //             } else {
        //                 printf("    %s [%zu] at %p\n", name, refcnt,
        //                 element);
        //             }
        //             free(name);
        //             fflush(stdout);
        //         }
    }

    ptrlist_free(&const_fields);
}

int scalanative_bubbleExceptionToPython(Object *obj) {
    printf("[bubbleExceptionToPython] Step 1\n");
    fflush(stdout);
    PyObject *msg =
        PyUnicode_FromString("scala.SomeException: something went wrong");

    if (msg == NULL)
        return -1;

    PyErr_SetObject(PyExc_RuntimeError, msg);
    Py_DECREF(msg);

    return 0;
}

static size_t TOTAL_ALLOCATED = 0L; // Track total allocated memory

PyTypeObject *scalanative_PyType_fromRtti(Rtti *info, bool enable_gc);

PyTypeObject *scalanative_PyType_allocFromRtti(Rtti *rtti, bool enable_gc) {
    if (rtti == NULL || PyErr_Occurred() != NULL) {
        printf("rtti == NULL || PyErr_Occurred() != NULL\n");
        fflush(stdout);
        PyErr_Print();
        return NULL;
    }

    char *name = Rtti_name(rtti);
    // printf("Allocating type \"%s\" (instance size = %d, gc = %d): ", name,
    //        rtti->size, enable_gc);
    // print_my_fields(rtti);
    // fflush(stderr);

    if (name == NULL) {
        printf("name == NULL\n");
        fflush(stdout);
        return NULL;
    }

    // bool is_array = Rtti_IsArray(rtti);

    PyType_Slot *slots = scalanative_PyType_generateSlots(rtti, name);

    unsigned int flags =
        Py_TPFLAGS_BASETYPE |
        Py_TPFLAGS_DISALLOW_INSTANTIATION | // we'll write constructors of our
                                            // own
        Py_TPFLAGS_IMMUTABLETYPE;

    if (enable_gc) {
        flags |= Py_TPFLAGS_HAVE_GC;
    }

    PyType_Spec spec = {.name = name,
                        .basicsize = rtti->size,
                        .itemsize = 0,
                        .flags = flags,
                        .slots = slots};

    PyObject *bases = NULL;

    if (rtti->superclass != NULL) {
        PyTypeObject *base =
            scalanative_PyType_fromRtti(rtti->superclass, enable_gc);

        if (base == NULL) {
            printf("[ERROR PYTY] Base is null \"%s\" %d\n", name, rtti->size);
            fflush(stderr);
            free(name);
            return NULL;
        }

        bases = (PyObject *)base;
    }

    PyObject *obj = PyType_FromSpecWithBases(&spec, bases);

    Py_XDECREF(bases);

    return (PyTypeObject *)obj;
}

PtrMap no_gc_pytypes = {.entries = NULL, .capacity = 0, .count = 0};

PyTypeObject *scalanative_PyType_fromRtti(Rtti *info, bool enable_gc) {
    if (enable_gc) {
        if (info->pyType == NULL) {
            info->pyType = scalanative_PyType_allocFromRtti(info, true);
        }

        return info->pyType;
    } else {
        if (no_gc_pytypes.capacity == 0) {
            ptrmap_init(&no_gc_pytypes, 16);
        }

        PyTypeObject *py_type = NULL;

        ptrmap_lookup(&no_gc_pytypes, info, (void **)&py_type);

        if (py_type == NULL) {
            py_type = scalanative_PyType_allocFromRtti(info, false);
            ptrmap_insert(&no_gc_pytypes, info, py_type);
        }

        return py_type;
    }
}

int scalanative_is_constant_Rtti(Rtti *info) {
    // char *name = Rtti_name(info);
    // size_t len = strlen(name);
    // int result = len > 0 && name[len - 1] == '$';
    // free(name);
    // return result;
    return (info->pySlots->flags & RTTI_FLAG_CONST) != 0;
}

void *scalanative_GC_alloc(Rtti *info, size_t _size) {
    // size = (size + 7) & ~((size_t)7); // alignment

    // char* name = Rtti_name(info);
    // printf("[OBJ] Allocating %s with size=%zu\n", name, _size);
    // free(name);

    PyTypeObject *py_type = scalanative_PyType_fromRtti(info, true);

    // Object *alloc = NULL;

    if (py_type == NULL) {
        printf("[ERROBJ] Was NOT able to get py_type\n");
        fflush(stdout);
        return NULL;
    }

    if (py_type->tp_basicsize % 8 != 0) {
        printf("[OBJ] HOPHOPHOP py_type->tp_basicsize = %zu\n",
               py_type->tp_basicsize);
    }

    if (py_type->tp_basicsize != _size) {
        printf("DISCREPANCY of sizes py_type->tp_basicsize=%zu and _size=%zu",
               py_type->tp_basicsize, _size);
        fflush(stdout);
    }

    // char *name = Rtti_name(info);
    // printf("[OBJ] Allocating %s with size=%zu\n", name, _size);
    Object *alloc = PyObject_GC_New(Object, py_type);
    // printf("  -> Object %s allocated at %p (size=%zu)\n", name, alloc,
    // py_type->tp_basicsize);
    // free(name);

    if (alloc == NULL) {
        return NULL;
    }

    // Py_SET_REFCNT(alloc, 0);
    // printf("%s\n", name);

    if (scalanative_is_constant_Rtti(info)) {
        // Py_INCREF(alloc);
        Py_SET_REFCNT(alloc, PY_SSIZE_T_MAX);
        // printf("  => constant module!");

        //         if (SN_CONST_OBJECTS.items == NULL) {
        //             ptrlist_init(&SN_CONST_OBJECTS, 16);
        //         }
        //
        //         ptrlist_add(&SN_CONST_OBJECTS, alloc);
    } else {
        ALLOCATED_NON_CONST_OBJECTS += 1;
        // printf("  => normal object");

        //         if (SN_OBJECTS.items == NULL) {
        //             ptrlist_init(&SN_OBJECTS, 16);
        //         }
        //
        //         ptrlist_add(&SN_OBJECTS, alloc);
    }

    memset((char *)alloc + sizeof(PyVarObject), 0,
           py_type->tp_basicsize - sizeof(PyVarObject));

    // if(py_type->tp_itemsize == 0) {
    // } else {
    //     Py_ssize_t nitems = (Py_ssize_t)((size - py_type->tp_basicsize) /
    //     py_type->tp_itemsize); alloc = PyObject_GC_NewVar(Object, py_type,
    //     nitems); if (alloc == NULL) {
    //         return NULL;
    //     }
    //     // Py_INCREF(alloc);
    //     // PyObject_GC_NewVar initializes PyObject_VAR_HEAD, but does not
    //     zero the rest memset((char *)alloc + sizeof(PyVarObject), 0, size -
    //     sizeof(PyVarObject));
    // }

    alloc->py.ob_size = 0;
    alloc->rtti = info;
    ALLOCATED_OBJECTS += 1;
    TOTAL_ALLOCATED += py_type->tp_basicsize;

    PyObject_GC_Track((PyObject *)alloc);

    return alloc;
}

void *scalanative_GC_alloc_small(Rtti *info, size_t size) {
    return scalanative_GC_alloc(info, size);
}

void *scalanative_GC_alloc_large(Rtti *info, size_t size) {
    return scalanative_GC_alloc(info, size);
}

void *scalanative_GC_alloc_array(Rtti *info, size_t length, size_t stride) {
    // size = (size + 7) & ~((size_t)7); // alignment

    // char *name = Rtti_name(info);
    // printf("[ARR] Allocating %s with size=%zu, len=%zu, stride=%zu\n", name,
    // size, length, stride); printf("[ARR] Allocating %s with len=%zu,
    // stride=%zu\n", name, length, stride);

    PyTypeObject *py_type = scalanative_PyType_fromRtti(info, true);

    if (py_type == NULL) {
        printf("[ERRARR] Was NOT able to get py_type\n");
        fflush(stdout);
        return NULL;
    }

    py_type->tp_itemsize = stride;

    size_t size_ = py_type->tp_basicsize + length * stride;
    size_t size = (size_ + 7) & ~((size_t)7); // alignment

    // Py_ssize_t nitems = length; // (Py_ssize_t)((size -
    // py_type->tp_basicsize) / py_type->tp_itemsize);
    Py_ssize_t nitems =
        (Py_ssize_t)((size - py_type->tp_basicsize) / py_type->tp_itemsize);
    // ArrayHeader* alloc = (ArrayHeader*) PyObject_GC_NewVar(Object, py_type,
    // nitems); ArrayHeader* alloc = PyObject_GC_NewVar(ArrayHeader, py_type,
    // nitems);
    ArrayHeader *alloc = PyObject_GC_NewVar(ArrayHeader, py_type, nitems);

    // printf("  -> Array %s allocated at %p (size=%zu, nitems=%zu for len
    // %zu)\n", name, alloc, size, nitems, length);
    // free(name);
    if (alloc == NULL) {
        return NULL;
    }

    // Py_SET_REFCNT(alloc, 0);

    // PyObject_GC_NewVar initializes PyObject_VAR_HEAD, but does not zero the
    // rest
    memset((char *)alloc + sizeof(PyVarObject), 0, size - sizeof(PyVarObject));

    // alloc->py.ob_size = length;
    alloc->rtti = info;
    TOTAL_ALLOCATED += size;
    ALLOCATED_OBJECTS += 1;
    ALLOCATED_NON_CONST_OBJECTS += 1;

    // ArrayHeader *alloc = (ArrayHeader *)scalanative_GC_alloc(info, size);
    alloc->length = length;
    alloc->stride = stride;

    //     if (SN_OBJECTS.items == NULL) {
    //         ptrlist_init(&SN_OBJECTS, 16);
    //     }
    //
    //     ptrlist_add(&SN_OBJECTS, alloc);

    PyObject_GC_Track((PyObject *)alloc);

    return alloc;
}

void scalanative_GC_collect() { PyGC_Collect(); }

void scalanative_GC_set_weak_references_collected_callback(
    WeakReferencesCollectedCallback callback) {}

#ifdef _WIN32
HANDLE scalanative_GC_CreateThread(LPSECURITY_ATTRIBUTES threadAttributes,
                                   SIZE_T stackSize, ThreadStartRoutine routine,
                                   RoutineArgs args, DWORD creationFlags,
                                   DWORD *threadId) {
    return CreateThread(threadAttributes, stackSize, routine, args,
                        creationFlags, threadId);
}
#else
int scalanative_GC_pthread_create(pthread_t *thread, pthread_attr_t *attr,
                                  ThreadStartRoutine routine,
                                  RoutineArgs args) {
    return pthread_create(thread, attr, routine, args);
}
#endif

// ScalaNativeGC interface stubs. None GC does not need STW
void scalanative_GC_set_mutator_thread_state(GC_MutatorThreadState unused) {}
void scalanative_GC_yield() {}
void scalanative_GC_add_roots(void *addr_low, void *addr_high) {}
void scalanative_GC_remove_roots(void *addr_low, void *addr_high) {}

static void exitWithOutOfMemory() {
    GC_LOG_ERROR("Out of heap space");
    exit(1);
}

size_t scalanative_GC_get_init_heapsize() {
    return Parse_Env_Or_Default("GC_INITIAL_HEAP_SIZE", 0L);
}

size_t scalanative_GC_get_max_heapsize() {
    return Parse_Env_Or_Default("GC_MAXIMUM_HEAP_SIZE", getMemorySize());
}

size_t scalanative_GC_get_used_heapsize() { return TOTAL_ALLOCATED; }

size_t scalanative_GC_stats_collection_total() { return -1L; }

size_t scalanative_GC_stats_collection_duration_total() { return -1L; }

void Prealloc_Or_Default() {}

void scalanative_GC_init() {
    GC_Log_Init();
    // Py_Initialize();
}

int scalanative_InitPySetType(Object *object) {
    Rtti *rtti = object->rtti;
    PyTypeObject *py_type = scalanative_PyType_fromRtti(rtti, false);

    if (py_type == NULL) {
        printf("Couldn't initialize constant object\n");
        fflush(stderr);
        return 1;
    }

    Py_SET_REFCNT(object, PY_SSIZE_T_MAX);
    Py_SET_TYPE(&object->py, py_type);

    // For debugging
    // char* name = Rtti_name(rtti);
    // const char* str = PyUnicode_AsUTF8(java_lang_Object_toString(object));
    // printf("[InitPySetType] %s at %p: toString=\"%s\"\n", name, object, str);
    // fflush(stdout);
    // free(name);

    return 0;
}

int PyBool_Check_fn(PyObject *object) { return PyBool_Check(object); }

int PyLong_Check_fn(PyObject *object) { return PyLong_Check(object); }

int PyFloat_Check_fn(PyObject *object) {
    return PyFloat_Check(object) || PyLong_Check(object);
}

int PyUnicode_Check_fn(PyObject *object) { return PyUnicode_Check(object); }

int scalanative_checkObjectType(PyObject *object, PyObject *cls);

__attribute__((used)) void Py_XIncRef(Object *object) { Py_XINCREF(object); }
__attribute__((used)) void Py_XDecRef(Object *object) { Py_XDECREF(object); }

__attribute__((used)) void scalanative_Py_XIncRef(Object *object) {
    Py_XINCREF(object);
}
__attribute__((used)) void scalanative_Py_XDecRef(Object *object) {
    Py_XDECREF(object);
}

__attribute__((used)) void scalanative_Py_XIncRefPrint(Object *object,
                                                       StringObject *msg) {
    // printf("INCREF Will print %p\n", msg);
    // fflush(stdout);
    char *m = asciiStringToCString(msg);
    printf("[%p] %s\n", object, m);
    fflush(stdout);
    free(m);

    Py_XINCREF(object);
}

__attribute__((used)) void scalanative_Py_XDecRefPrint(Object *object,
                                                       StringObject *msg) {
    // printf("DECREF Will print %p\n", msg);
    // fflush(stdout);

    char *m = asciiStringToCString(msg);
    printf("[%p] %s\n", object, m);
    fflush(stdout);
    free(m);

    Py_XDECREF(object);
}

void Py_CondDecRef(Object *result, Object *a) {
    if (result == NULL) {
        return;
    }
}

void scalanative_DebugPrint(StringObject *msg) {
    // char *m = asciiStringToCString(msg);
    // printf("%s", m);
    // fflush(stdout);
    // free(m);
}

void scalanative_DebugPrintPointer(void *ptr) {
    printf("%p", ptr);
    fflush(stdout);
}

void scalanative_DebugPrintValue(Object *obj) {
    if (obj == NULL) {
        printf("%p [null value]", obj);
        fflush(stdout);
        return;
    }
    printf("%p [", obj);
    fflush(stdout);
    char *name = Rtti_name(obj->rtti);
    printf("%s]", name);
    free(name);
    fflush(stdout);
}

#endif
