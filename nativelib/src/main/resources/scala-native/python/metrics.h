// #ifn defined(SCALANATIVE_PYTHON_METRICS)
#pragma once

#include "shared/ptrlist.h"
#include <stdlib.h>
#include <stdio.h>

static size_t ALLOCATED_OBJECTS = 0L;
static size_t ALLOCATED_NON_CONST_OBJECTS = 0L;
static size_t FREED_OBJECTS = 0L;

static PtrList SN_OBJECTS = {.items = NULL, .capacity = 0, .count = 0};
static PtrList SN_CONST_OBJECTS = {.items = NULL, .capacity = 0, .count = 0};
