////////////////////////////////////////////////////////////////
// Runtime error support library for ASL's C backend
//
// Copyright (C) 2022-2026 Intel Corporation
// SPDX-License-Identifier: BSD-3-Clause
////////////////////////////////////////////////////////////////

#ifndef ASL_ERROR_H
#define ASL_ERROR_H

#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

#define ASL_NORETURN __attribute__((__noreturn__))

ASL_NORETURN void ASL_error(const char *loc, const char *msg);

#define ASL_error_unmatched_case(loc) ASL_error(loc, "unmatched case statement")

ASL_NORETURN void ASL_runtime_error(const char *msg);

#define ASL_runtime_error_if(cond, msg) if (cond) ASL_runtime_error(msg);

#ifdef NDEBUG
    #define ASL_assert(expr, msg, cond)
#else
    #define ASL_assert(expr, msg, cond) do { if (!(cond)) ASL_assert_failed((expr), (msg)); } while(0)
#endif

void ASL_assert_failed(const char* loc, const char* expr);

ASL_NORETURN void ASL_end_execution(bool success);

#ifdef __cplusplus
}
#endif

#endif  // ASL_ERROR_H

////////////////////////////////////////////////////////////////
// End
////////////////////////////////////////////////////////////////
