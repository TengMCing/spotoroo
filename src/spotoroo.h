#ifndef SPOTOROO_H
#define SPOTOROO_H

#include <Rinternals.h>

/* Registered .Call entry points (see init.c). */
SEXP C_local_clustering(SEXP lon, SEXP lat, SEXP adjDist);
SEXP C_update_membership(SEXP lon, SEXP lat, SEXP global_membership,
                         SEXP local_membership, SEXP indexes);

#endif /* SPOTOROO_H */
