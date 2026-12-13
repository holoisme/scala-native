#if defined(SCALANATIVE_GC_PYTHON)

#include <Python.h>
#include "shared/MemoryMap.h"
#include "shared/ScalaNativeGC.h"
#include <assert.h>
#include "python/metrics.h"

#define LAST_FIELD_OFFSET -1

extern StringObject *scalanative_objectToString(Object *self);

static PyObject *java_lang_Object_toString(Object *self) {
    StringObject *str = scalanative_objectToString(self);
    uint16_t *chars = str->value->values;
    PyObject *obj = PyUnicode_DecodeUTF16(
        (const char *)chars, str->value->header.length * sizeof(uint16_t), NULL,
        NULL);
    // char *rtti_name = Rtti_name(self->rtti);
    Py_DECREF(str);
    // printf("java_lang_Object_toString Decrementing %s\n", rtti_name);
    // free(rtti_name);
    return obj;
}

static void print_my_fields(Rtti *rtti) {
    // int i = 0;
    PyField *field = rtti->pySlots->fields;
    while (field != NULL && field->name != NULL) {
        printf("%s (%d) ", field->name, field->offset);
        field += 1;
    }
    printf("\n");
    fflush(stdout);
}

static int scalanative_tp_traverse(PyObject *self_obj, visitproc visit,
                                   void *arg) {
    // 1. Visit the type itself if scalanative_PyType_fromRtti allocates heap
    // types
    Py_VISIT(Py_TYPE(self_obj));

    Object *self = (Object *)self_obj;
    Rtti *rtti = self->rtti;
    if (rtti == NULL) {
        return 0;
    }

    if (Object_IsWeakReference(self)) {
        return 0;
    }

    Py_ssize_t refcnt = Py_REFCNT(self_obj);

    // char *name = Rtti_name(rtti);
    // printf("tp_traverse %s<%zu> at %p : ", name, refcnt, self);
    // fflush(stdout);

    if (Object_IsArray(self)) {
        // printf("  %s is an array\n", name);
        // fflush(stdout);
        ArrayHeader *arr = (ArrayHeader *)self;
        PyObject **elements = (PyObject **)((char *)arr + sizeof(ArrayHeader));
        // printf("array length of %d\n", arr->length);
        // fflush(stdout);
        if (arr->stride != sizeof(void *)) {
            // printf("  array doesn't have any ref (stride = %d)\n",
            // arr->stride); fflush(stdout);
            return 0;
        }
        for (int32_t i = 0; i < arr->length; i++) {
            PyObject *element = elements[i];
            if (element == NULL)
                continue;

            PyTypeObject *field_type = Py_TYPE(element);

            if (field_type == NULL ||
                field_type == (void *)-1 /*0xffffffffffffffff*/)
                continue;

            // printf("  visiting element %d at %p\n", i, element);
            // fflush(stdout);
            Py_VISIT(elements[i]);
            // printf("  visited element %d.\n", i);
            // fflush(stdout);
        }
        return 0;
    }

    int32_t *offsets = rtti->refFieldOffsets;
    if (offsets != NULL) {
        // printf("  %s is an object with offsets\n", name);
        // printf("object with fields ");
        // print_my_fields(rtti);
        // fflush(stdout);

        for (size_t i = 0; offsets[i] != -1; i++) {
            PyObject **field = (PyObject **)((char *)self + offsets[i]);

            if (*field == NULL)
                continue;

            // printf("  fetching %d [%zu]... (%s), *field = %p : ", offsets[i],
            // i, name, *field); fflush(stdout);

            PyTypeObject *field_type = Py_TYPE(*field);

            if (field_type == NULL || field_type == (void *)-1) {
                continue;
            }

            Py_VISIT(*field);
        }
    }

    return 0;
}

static int scalanative_tp_clear(PyObject *self_obj) {
    Object *self = (Object *)self_obj;
    Rtti *rtti = self->rtti;
    if (rtti == NULL) {
        return 0;
    }

    Py_ssize_t refcnt = Py_REFCNT(self_obj);

    // char *name = Rtti_name(rtti);
    // printf("tp_clear %s<%zu> at %p ", name, refcnt, self);

    if (Object_IsArray(self)) {
        ArrayHeader *arr = (ArrayHeader *)self;
        // printf("array of size = %d\n", arr->length);
        PyObject **elements = (PyObject **)((char *)arr + sizeof(ArrayHeader));
        if (arr->stride != sizeof(void *)) {
            // printf("  > array doesn't have any ref (stride = %d)\n",
            // arr->stride);
            return 0;
        }
        for (int32_t i = 0; i < arr->length; i++) {
            if (elements[i] == NULL)
                continue;

            Py_CLEAR(elements[i]);
        }
        arr->length = 0;
        return 0;
    }

    int32_t *offsets = rtti->refFieldOffsets;
    if (offsets != NULL) {
        // printf("  > %s is an object with offsets\n", name);
        // printf("object with fields ");
        // print_my_fields(rtti);
        // fflush(stdout);

        for (size_t i = 0; offsets[i] != -1; i++) {
            PyObject **field = (PyObject **)((char *)self + offsets[i]);
            if (*field == NULL)
                continue;

            // printf("   => clearing field %zu: %p\n", i, *field);
            Py_CLEAR(*field);
        }
    }

    return 0;
}

static void scalanative_tp_dealloc(PyObject *self_obj) {
    PyTypeObject *tp = Py_TYPE(self_obj);

    if (tp == NULL || tp == (void *)-1)
        return;

    Object *self = (Object *)self_obj;
    Rtti *rtti = self->rtti;
    if (rtti == NULL) {
        return;
    }

    // char *name = Rtti_name(rtti);
    // printf("dealloc %s... (%p) [%zu/%zu]\n", name, self, FREED_OBJECTS + 1,
    //        ALLOCATED_NON_CONST_OBJECTS);
    // fflush(stdout);
    // free(name);
    FREED_OBJECTS += 1;

    // 1. Remove from cyclic GC tracking BEFORE mutating or clearing fields
    PyObject_GC_UnTrack(self_obj);

    // 2. Release all outgoing PyObject* references (idempotent if tp_clear
    // already ran)
    scalanative_tp_clear(self_obj);

    // 3. Free the underlying GC-allocated memory (calls PyObject_GC_Del)
    tp->tp_free(self_obj);

    // ptrlist_delete(&SN_OBJECTS, self);
}

static PyType_Slot java_lang_Object[] = {{Py_tp_str, java_lang_Object_toString},
                                         {0, NULL}};

#endif
