#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <R_ext/Visibility.h>

#include "spotoroo.h"

static const R_CallMethodDef callMethods[] = {
    {"C_local_clustering", (DL_FUNC) &C_local_clustering, 3},
    {"C_update_membership", (DL_FUNC) &C_update_membership, 5},
    {NULL, NULL, 0}
};

void attribute_visible R_init_spotoroo(DllInfo *dll)
{
    R_registerRoutines(dll, NULL, callMethods, NULL, NULL);
    R_useDynamicSymbols(dll, FALSE);
    R_forceSymbols(dll, TRUE);
}
