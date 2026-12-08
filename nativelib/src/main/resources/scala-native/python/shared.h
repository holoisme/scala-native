#if defined(SCALANATIVE_GC_PYTHON)

#include <stdio.h>
#include <Python.h>
#include "shared/MemoryMap.h"
#include "shared/ScalaNativeGC.h"

int32_t cached_bool_id;
int32_t cached_byte_id;
int32_t cached_char_id;
int32_t cached_short_id;
int32_t cached_integer_id;
int32_t cached_long_id;
int32_t cached_float_id;
int32_t cached_double_id;

PyObject *scalanative_unboxToPython_fastpath(Object *val) {
    if (val->rtti->rt.id == cached_bool_id) {
        return PyBool_FromLong(*(long *)&val->fields[0]);
    } else if (val->rtti->rt.id == cached_byte_id) {
        return PyLong_FromInt32(*(int8_t *)&val->fields[0]);
    } else if (val->rtti->rt.id == cached_char_id) {
        return PyLong_FromInt32(*(int16_t *)&val->fields[0]);
    } else if (val->rtti->rt.id == cached_short_id) {
        return PyLong_FromInt32(*(int16_t *)&val->fields[0]);
    } else if (val->rtti->rt.id == cached_integer_id) {
        return PyLong_FromInt32(*(int32_t *)&val->fields[0]);
    } else if (val->rtti->rt.id == cached_long_id) {
        return PyLong_FromInt32(*(int64_t *)&val->fields[0]);
    } else if (val->rtti->rt.id == cached_float_id) {
        return PyFloat_FromDouble(*(float *)&val->fields[0]);
    } else if (val->rtti->rt.id == cached_double_id) {
        return PyFloat_FromDouble(*(double *)&val->fields[0]);
    }

    return NULL;
}

PyObject *scalanative_unboxToPython_slowpath(Object *val) {
    char *name = Rtti_name(val->rtti);

    if (!strcmp(name, "java.lang.Boolean")) {
        cached_bool_id = val->rtti->rt.id;
        free(name);
        return PyBool_FromLong(*(long *)&val->fields[0]);
    }

    if (!strcmp(name, "java.lang.Byte")) {
        cached_byte_id = val->rtti->rt.id;
        free(name);
        return PyLong_FromInt32(*(int8_t *)&val->fields[0]);
    }

    if (!strcmp(name, "java.lang.Character")) {
        cached_char_id = val->rtti->rt.id;
        free(name);
        return PyLong_FromInt32(*(int16_t *)&val->fields[0]);
    }

    if (!strcmp(name, "java.lang.Short")) {
        cached_short_id = val->rtti->rt.id;
        free(name);
        return PyLong_FromInt32(*(int16_t *)&val->fields[0]);
    }

    if (!strcmp(name, "java.lang.Integer")) {
        cached_integer_id = val->rtti->rt.id;
        free(name);
        return PyLong_FromInt32(*(int32_t *)&val->fields[0]);
    }

    if (!strcmp(name, "java.lang.Long")) {
        cached_long_id = val->rtti->rt.id;
        free(name);
        return PyLong_FromLong(*(int64_t *)&val->fields[0]);
    }

    if (!strcmp(name, "java.lang.Float")) {
        cached_float_id = val->rtti->rt.id;
        free(name);
        return PyFloat_FromDouble(*(float *)&val->fields[0]);
    }

    if (!strcmp(name, "java.lang.Double")) {
        cached_double_id = val->rtti->rt.id;
        free(name);
        return PyFloat_FromDouble(*(double *)&val->fields[0]);
    }

    return (PyObject *)val;
}

__attribute__((used)) PyObject *scalanative_unboxToPython(Object *val) {
    PyObject *fast_result = scalanative_unboxToPython_fastpath(val);

    if (fast_result != NULL)
        return fast_result;

    return scalanative_unboxToPython_slowpath(val);
}

__attribute__((used)) int scalanative_py_check_arg_count(PyObject *args,
                                                         Py_ssize_t expected) {
    Py_ssize_t actual = PyTuple_Size(args);

    if (actual < 0) {
        /* PyTuple_Size already set the Python exception. */
        return -1;
    }

    if (actual != expected) {
        PyErr_Format(PyExc_TypeError,
                     "expected %zd positional arguments, got %zd", expected,
                     actual);
        return -1;
    }

    return 0;
}

__attribute__((used)) PyObject *scalanative_python_none(void) {
    return Py_None;
}

__attribute__((used)) PyObject *scalanative_python_bool(int value) {
    return PyBool_FromLong(value != 0);
}

__attribute__((used)) PyObject *scalanative_python_no_matching_overload(void) {
    PyErr_SetString(PyExc_TypeError,
                    "no overload matches the number of positional arguments");
    return NULL;
}

#endif
