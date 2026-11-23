#if defined(SCALANATIVE_GC_PYTHON)

#include <Python.h>
#include "shared/MemoryMap.h"
#include "shared/ScalaNativeGC.h"
#include <assert.h>

#define LAST_FIELD_OFFSET -1

extern StringObject* scalanative_objectToString(Object* self);

static PyObject *java_lang_Object_toString(Object *self) {
    StringObject* str = scalanative_objectToString(self);
    uint16_t* chars = str->value->values;
    PyObject* obj = PyUnicode_DecodeUTF16(
        (const char *)chars,
        str->value->header.length * sizeof(uint16_t),
        NULL,
        NULL
    );
    Py_DECREF(str);
    return obj;
}

static void java_lang_Object_$dealloc(Object *self) {
    int32_t *refFieldOffsets = self->rtti->refFieldOffsets;


    // tp_traverse
    // tp_clear
    for (int i = 0; refFieldOffsets[i] != LAST_FIELD_OFFSET; i++) {
        size_t fieldOffset = (size_t)refFieldOffsets[i];
        Field_t *fieldRef = (Field_t *)((int8_t *)self + fieldOffset);
        Object* fieldObject = (Object*)fieldRef;

        Py_ssize_t cnt = Py_REFCNT(fieldObject);

        // object.field = something;

        if(cnt > 1) {
            Py_DECREF(fieldObject);
        }
    }
}

// static PyObject*
// MyObject_dynamic_method(PyObject *self, PyObject *args) {
//     // 'self' here will be the object passed into PyCFunction_NewEx
//     Py_RETURN_NONE;
// }

// static PyObject* java_lang_Object_$getattro(PyObject *self, PyObject *name) {
//     static PyMethodDef dynamic_method_def = {
//         "dynamic_method",             // __name__ of the function
//         MyObject_dynamic_method,      // C implementation
//         METH_VARARGS,                 // Flags
//         NULL
//     };

//     if (PyUnicode_Check(name) && PyUnicode_CompareWithASCIIString(name, "dynamic_method") == 0) {

//         // PyCFunction_NewEx(PyMethodDef *ml, PyObject *self, PyObject *module)
//         // Passing 'self' as the second parameter creates a bound method.
//         PyObject *func = PyCFunction_NewEx(&dynamic_method_def, self, NULL);

//         if (func == NULL) {
//             return NULL;
//         }

//         return func;
//     }

//     // Fall back to normal attribute lookup (fields, slots, methods)
//     return PyObject_GenericGetAttr(self, name);
// }

static PyType_Slot java_lang_Object[] = {
    { Py_tp_str, java_lang_Object_toString },
    { Py_tp_dealloc, java_lang_Object_$dealloc },
    // { Py_tp_getattro, java_lang_Object_$getattro },
    { 0, NULL }
};

#endif
