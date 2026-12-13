#if defined(SCALANATIVE_GC_PYTHON)

#include <Python.h>
#include "shared/MemoryMap.h"
#include <assert.h>

#include "object.h"
#include "arrays.h"
#include "option.h"

typedef struct {
    const char *name;
    PyType_Slot *slots;
} SlotEntry;

static PyType_Slot slots_none[] = {{0, NULL}};

static SlotEntry ALL_SLOTS[] = {
    {.name = "java.lang.Object", .slots = java_lang_Object},
    // {
    //     .name = "scala.scalanative.runtime.Array",
    //     .slots = scala_scalanative_runtime_Array
    // },
    // {
    //     .name = "scala.scalanative.runtime.IntArray",
    //     .slots = scala_scalanative_runtime_IntArray
    // },
    // {
    //     .name = "scala.Some",
    //     .slots = scala_Some
    // },
    // {
    //     .name = "scala.None$",
    //     .slots = scala_None$
    // },

    {NULL}};

PyType_Slot *scalanative_PyType_findBaseSlots(Rtti *rtti, const char *name) {
    SlotEntry *entry = ALL_SLOTS;

    while (entry->name != NULL) {
        if (strcmp(name, entry->name) == 0) {
            return entry->slots;
        }
        entry += 1;
    }

    return slots_none;
}

PyType_Slot *scalanative_PyType_addSlot(PyType_Slot *slots, PyType_Slot slot) {
    if (slot.slot == 0 || slot.pfunc == 0) {
        return slots;
    }

    PyType_Slot *ptr = slots;
    ssize_t len = 0;
    while (ptr->slot != 0) {
        ptr += 1;
        len += 1;
    }

    // printf("Found len %zu, reallocating to %zu\n", len, len + 1 + 1);
    // fflush(stdout);

    PyType_Slot *reallocation = calloc(len + 1 + 1, sizeof(PyType_Slot));

    for (ssize_t i = 0; i < len; i++) {
        reallocation[i] = slots[i];
    }

    reallocation[len] = slot;

    return reallocation;
}

static Py_ssize_t
scalanative_object_sq_length_with(Object *self, PyObject *args, Rtti *rtti) {
    if (rtti->pySlots->meth_length != NULL) {
        PyObject *result = rtti->pySlots->meth_length((PyObject *)self, args);
        return PyLong_AsSsize_t(result);
    }

    if (rtti->superclass == NULL)
        return 0;

    return scalanative_object_sq_length_with(self, args,
                                             self->rtti->superclass);
}

static Py_ssize_t scalanative_object_sq_length(Object *self) {
    PyObject *args = PyTuple_New(0);
    Py_ssize_t result =
        scalanative_object_sq_length_with(self, args, self->rtti);
    Py_DecRef(args);
    return result;
}

PyObject *scalanative_object_tp_call_with(Object *self, PyObject *args,
                                          Rtti *rtti) {
    if (rtti->pySlots->meth_apply != NULL) {
        PyObject *result = rtti->pySlots->meth_apply((PyObject *)self, args);
        Py_IncRef(result);
        return result;
    }

    if (rtti->superclass == NULL)
        return NULL;

    return scalanative_object_tp_call_with(self, args, self->rtti->superclass);
}

PyObject *scalanative_object_tp_call(Object *self, PyObject *args,
                                     PyObject *kwargs) {
    return scalanative_object_tp_call_with(self, args, self->rtti);
}

static PyObject *scalanative_object_sq_item(Object *self, Py_ssize_t index) {
    if (index < 0 || index >= scalanative_object_sq_length(self)) {
        return NULL;
    }

    PyObject *args = PyTuple_New(1);
    PyTuple_SET_ITEM(args, 0, PyLong_FromSsize_t(index));
    PyObject *result = scalanative_object_tp_call_with(self, args, self->rtti);
    Py_DecRef(args);
    return result;

    //     if(index < 0 || index >= self->length) {
    //         return NULL;
    //     }
    //
    //     int* values = (int*)(self + 1);
    //     return PyLong_FromInt32(values[index]);
}

static PyObject *scalanative_convertFieldToPy(word_t *field, int ty) {
    if (ty == FIELD_TY_BOOL) {
        return PyBool_FromLong((long)*(int8_t *)&field);
    } else if (ty == FIELD_TY_BYTE) {
        return PyLong_FromSsize_t((ssize_t) * (int8_t *)&field);
    } else if (ty == FIELD_TY_CHAR) {
        return PyLong_FromSsize_t((ssize_t) * (int16_t *)&field);
    } else if (ty == FIELD_TY_SHORT) {
        return PyLong_FromSsize_t((ssize_t) * (int16_t *)&field);
    } else if (ty == FIELD_TY_INT) {
        return PyLong_FromSsize_t((ssize_t) * (int32_t *)&field);
    } else if (ty == FIELD_TY_LONG) {
        return PyLong_FromSsize_t((ssize_t)field);
    } else if (ty == FIELD_TY_FLOAT) {
        return PyFloat_FromDouble(*(float *)&field);
    } else if (ty == FIELD_TY_DOUBLE) {
        return PyFloat_FromDouble(*(double *)&field);
    }
    // else if(ty == FIELD_TY_STRING) {
    //     if(field == NULL)
    //         return Py_None;
    //     return (PyObject*)field;
    // }
    // else if(ty == FIELD_TY_REF) {
    //     if(field == NULL)
    //         return Py_None;
    //     return (PyObject*)field;
    // }

    if (field == NULL)
        return Py_None;

    return (PyObject *)field;
}

// TODO: add bound checks for numerical types
static void scalanative_convertPyToField(PyObject *obj, int ty,
                                         Field_t *raw_dest) {
    if (ty == FIELD_TY_BOOL) {
        int8_t *dest = (int8_t *)raw_dest;
        if (!PyBool_Check(obj)) {
            PyErr_SetString(PyExc_TypeError,
                            "Incorrect argument type: expecting a boolean");
            return;
        }

        if (Py_IsTrue(obj)) {
            *dest = 1;
        } else {
            *dest = 0;
        }

        return;
    } else if (ty == FIELD_TY_BYTE) {
        int8_t *dest = (int8_t *)raw_dest;
        if (!PyLong_Check(obj)) {
            PyErr_SetString(PyExc_TypeError,
                            "Incorrect argument type: expecting a byte");
            return;
        }

        *dest = PyLong_AsLong(obj);
        return;
    } else if (ty == FIELD_TY_CHAR) {
        int16_t *dest = (int16_t *)raw_dest;
        if (!PyLong_Check(obj)) {
            PyErr_SetString(PyExc_TypeError,
                            "Incorrect argument type: expecting a char");
            return;
        }

        *dest = PyLong_AsLong(obj);
        return;
    } else if (ty == FIELD_TY_LONG) {
        int16_t *dest = (int16_t *)raw_dest;
        if (!PyLong_Check(obj)) {
            PyErr_SetString(PyExc_TypeError,
                            "Incorrect argument type: expecting a short");
            return;
        }

        *dest = PyLong_AsLong(obj);
        return;
    } else if (ty == FIELD_TY_INT) {
        int32_t *dest = (int32_t *)raw_dest;
        if (!PyLong_Check(obj)) {
            PyErr_SetString(PyExc_TypeError,
                            "Incorrect argument type: expecting an int");
            return;
        }

        *dest = PyLong_AsLong(obj);
        return;
    } else if (ty == FIELD_TY_LONG) {
        int64_t *dest = (int64_t *)raw_dest;
        if (!PyLong_Check(obj)) {
            PyErr_SetString(PyExc_TypeError,
                            "Incorrect argument type: expecting a long");
            return;
        }

        *dest = PyLong_AsLong(obj);
        return;
    } else if (ty == FIELD_TY_FLOAT) {
        float *dest = (float *)raw_dest;
        if (!PyFloat_Check(obj) && !PyLong_Check(obj)) {
            PyErr_SetString(PyExc_TypeError,
                            "Incorrect argument type: expecting a float");
            return;
        }

        *dest = PyFloat_AsDouble(obj);
        return;
    } else if (ty == FIELD_TY_DOUBLE) {
        double *dest = (double *)raw_dest;
        if (!PyFloat_Check(obj) && !PyLong_Check(obj)) {
            PyErr_SetString(PyExc_TypeError,
                            "Incorrect argument type: expecting a double");
            return;
        }

        *dest = PyFloat_AsDouble(obj);
        return;
    } else if (ty == FIELD_TY_STRING) {
        if (PyUnicode_Check(obj)) {
            // todo
            *raw_dest = (Field_t)obj;
        } else {
            // todo
            *raw_dest = (Field_t)obj;
        }
        return;
    }
    // else if(ty == FIELD_TY_REF) {
    //     return (unsigned long)obj;
    // }

    *raw_dest = (Field_t)obj;
}

Field_t *getattr_offset(Object *self, PyField *field) {
    // if(field->offset == 0) {
    //     return self->fields;
    // }

    return (Field_t *)(((char *)self) + field->offset);
}

static PyObject *scalanative_object_getattro(Object *self, PyObject *name) {
    if (self->rtti->pySlots->fields != NULL) {
        PyField *field = self->rtti->pySlots->fields;
        const char *attr_name = PyUnicode_AsUTF8(name);

        while (field->name != NULL) {
            if (!strcmp(field->name, attr_name)) {
                Field_t *field_value = getattr_offset(
                    self, field); // self->fields + field->offset;
                // printf("field %s addr = %p\n", field->name, field_value);
                PyObject *result =
                    scalanative_convertFieldToPy(*field_value, field->ty);
                // printf("getattr result: %p\n", result);
                // fflush(stdout);
                Py_IncRef(result);
                return result;
            }
            field += 1;
        }
    }

    return PyObject_GenericGetAttr((PyObject *)self, name);
}

static int scalanative_object_setattro(Object *self, PyObject *name,
                                       PyObject *value) {
    if (self->rtti->pySlots->fields != NULL) {
        PyField *field = self->rtti->pySlots->fields;
        const char *attr_name = PyUnicode_AsUTF8(name);

        while (field->name != NULL) {
            if (!strcmp(field->name, attr_name)) {
                if (field->flags & FIELD_FLAG_CONST) {
                    PyErr_SetString(PyExc_TypeError,
                                    "Trying to mutate an immutable field");
                    return -1;
                }

                Field_t *field_value = getattr_offset(
                    self, field); // self->fields + field->offset;
                // *field_value = (Field_t)
                scalanative_convertPyToField(value, field->ty, field_value);
                // return scalanative_convertFieldToPy(*field_value, field->ty);

                return 0;
            }
            field += 1;
        }
    }

    return PyObject_GenericSetAttr((PyObject *)self, name, value);
}

PyType_Slot *scalanative_PyType_generateSlots(Rtti *rtti, const char *name) {
    PyType_Slot *entry = scalanative_PyType_findBaseSlots(rtti, name);

    // TODO GC
    PyType_Slot traverse_slot = {Py_tp_traverse, scalanative_tp_traverse};
    entry = scalanative_PyType_addSlot(entry, traverse_slot);

    PyType_Slot clear_slot = {Py_tp_clear, scalanative_tp_clear};
    entry = scalanative_PyType_addSlot(entry, clear_slot);

    PyType_Slot dealloc_slot = {Py_tp_dealloc, scalanative_tp_dealloc};
    entry = scalanative_PyType_addSlot(entry, dealloc_slot);

    PyType_Slot free_slot = {Py_tp_free, PyObject_GC_Del};
    entry = scalanative_PyType_addSlot(entry, free_slot);

    // printf("Allocating type: %s\n", name);

    if (rtti->pySlots != NULL) {
        // printf("  rtti->pySlots != NULL\n");
        if (rtti->pySlots->methods != NULL) {
            // printf("  rtti->pySlots->methods != NULL\n");
            PyType_Slot method_slot = {Py_tp_methods, rtti->pySlots->methods};
            entry = scalanative_PyType_addSlot(entry, method_slot);
            // printf("  %p", rtti->pySlots->methods);

            PyMethodDef *methods = rtti->pySlots->methods;
            while (methods != NULL) {
                if (methods->ml_name == NULL) {
                    break;
                }
                // fprintf(stdout, "  Found method: %s\n", methods->ml_name);
                // fflush(stdout);
                if (!strcmp(methods->ml_name, "apply")) {
                    // fprintf(stdout, "  Yay! Found apply\n");
                    // fflush(stdout);
                    rtti->pySlots->meth_apply = methods->ml_meth;
                } else if (!strcmp(methods->ml_name, "length") ||
                           !strcmp(methods->ml_name, "size")) {
                    rtti->pySlots->meth_length = methods->ml_meth;
                }
                methods += 1;
            }

            if (rtti->pySlots->meth_apply != NULL) {
                PyType_Slot apply_slot = {Py_tp_call,
                                          scalanative_object_tp_call};
                entry = scalanative_PyType_addSlot(entry, apply_slot);

                PyType_Slot index_slot = {Py_sq_item,
                                          scalanative_object_sq_item};
                entry = scalanative_PyType_addSlot(entry, index_slot);
            }

            if (rtti->pySlots->meth_length != NULL) {
                PyType_Slot len_slot = {Py_sq_length,
                                        scalanative_object_sq_length};
                entry = scalanative_PyType_addSlot(entry, len_slot);
            }

            // scalanative_object_sq_length
        }

        // printf("Checking for fields in %s:\n", name);
        // fflush(stdout);
        if (rtti->pySlots->fields != NULL) {
            PyField *field = rtti->pySlots->fields;
            while (field->name != NULL) {
                // printf("  Field: %s, offset: %d, ty: %d, flags: %d\n",
                // field->name, field->offset, field->ty, field->flags);
                // fflush(stdout);
                field += 1;
            }

            PyType_Slot getattro_slot = {Py_tp_getattro,
                                         scalanative_object_getattro};
            entry = scalanative_PyType_addSlot(entry, getattro_slot);

            PyType_Slot setattro_slot = {Py_tp_setattro,
                                         scalanative_object_setattro};
            entry = scalanative_PyType_addSlot(entry, setattro_slot);
        }
    }

    return entry;
}

#endif

// char* name = Rtti_name(self->rtti);
// fprintf(stdout, "tp_call with %s\n", name);
// fflush(stdout);
// free(name);
// PyMethodDef* methods = self->rtti->pySlots->methods;

// while(methods != NULL) {
//     if(methods->ml_name == NULL) {
//         break;
//     }
//     // fprintf(stdout, "> Searching for apply: %s\n", methods->ml_name);
//     // fflush(stdout);
//     if(!strcmp(methods->ml_name, "apply")) {
//         // fprintf(stdout, "> FOUND APPLY YAY\n");
//         // fflush(stdout);
//         return methods->ml_meth((PyObject*) self, args);
//     }
//     methods += 1;
// }

// if(rtti->pySlots == NULL) {
//     fprintf(stderr, "py slots == NULL\n");
//     fflush(stderr);
// } else {
//     PyMethodDef* methods = rtti->pySlots->methods;
//     if(methods == NULL) {
//         fprintf(stderr, "methods == NULL\n");
//         fflush(stderr);
//     } else {
//         while(methods != NULL) {
//             if(methods->ml_name == NULL) {
//                 fprintf(stdout, "Stop! (found null name)\n");
//                 fflush(stdout);
//                 break;
//             }
//             fprintf(stdout, "Found method: %s\n", methods->ml_name);
//             fflush(stdout);
//             methods += 1;
//         }
//     }
// }
