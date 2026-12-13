/*
 * Propagate local clustering results from one time window into the global
 * membership vector.
 *
 * This C implementation replaces the functionality previously implemented
 * in R/update_membership.R. The propagation rules remain unchanged:
 *
 *  - If a window contains no previously labelled hot spots, its local
 *    clusters are assigned new global labels, starting after the current
 *    maximum label.
 *  - If all hot spots in a window are already labelled, the membership
 *    vector remains unchanged.
 *  - Otherwise, each unlabelled hot spot in a local cluster that contains
 *    previously labelled hot spots inherits the label of its nearest
 *    labelled hot spot. Unlabelled hot spots in local clusters with no
 *    previously labelled members are assigned new global labels.
 *
 * The performance improvement comes from avoiding repeated scans of all
 * labelled hot spots. The previous R implementation applied the
 * nearest-labelled-neighbour rule one query at a time, rebuilding the
 * candidate list from the entire set of labelled points for every query.
 * This implementation instead groups labelled hot spots by local cluster
 * once per window, allowing each query to scan only the labelled members
 * of its own local cluster.
 *
 * Distances are calculated using geodist's "cheap" measure, including its
 * behaviour of deriving the cosine factor from the midpoint of the latitude
 * range supplied to each call. The previous R implementation called
 * `geodist` separately for each query, passing the query point together with
 * its candidate list. This implementation reproduces the same bounding box
 * for each distance calculation.
 */

#include <R.h>
#include <Rinternals.h>
#include <math.h>
#include <stdint.h>
#include <string.h>
#include <limits.h>

#include "spotoroo.h"

#define SPOTOROO_METRES_NS 20003930.0
#define SPOTOROO_METRES_EW 40007862.917

#define SPOTOROO_INTERRUPT_EVERY 4096

typedef struct {
    double key;
    int used;
    int grp;
} spotoroo_slot;

static int cmp_double_asc(const void *pa, const void *pb)
{
    double a = *(const double *) pa;
    double b = *(const double *) pb;
    return (a > b) - (a < b);
}

static size_t next_power_of_two(size_t x)
{
    size_t p = 1;
    while (p < x) {
        p <<= 1;
    }
    return p;
}

static size_t slot_hash(double key)
{
    uint64_t bits;
    memcpy(&bits, &key, sizeof bits);
    bits ^= bits >> 33;
    bits *= 0xff51afd7ed558ccdULL;
    bits ^= bits >> 33;
    bits *= 0xc4ceb9fe1a85ec53ULL;
    bits ^= bits >> 33;
    return (size_t) bits;
}

/* Look up `key`; insert it with group `grp` when absent and `insert` is set. */
static spotoroo_slot *slot_find(spotoroo_slot *table, size_t mask,
                                double key, int insert, int grp)
{
    size_t h = slot_hash(key) & mask;

    for (;;) {
        spotoroo_slot *s = table + h;
        if (!s->used) {
            if (insert) {
                s->used = 1;
                s->key = key;
                s->grp = grp;
                return s;
            }
            return NULL;
        }
        if (s->key == key) {
            return s;
        }
        h = (h + 1) & mask;
    }
}

/* out[pos[i]] = maxg + rank(local[pos[i]]), the ranks being the positions of
 * the values in sorted unique order -- i.e. what adjust_membership() computes
 * with factor(). */
static void rank_adjust(double *out, const int *pos, int npos,
                        const double *local, double maxg)
{
    int i, m = 0;
    double *vals = (double *) R_alloc((size_t) npos, sizeof(double));
    int *rank = (int *) R_alloc((size_t) npos, sizeof(int));

    for (i = 0; i < npos; i++) {
        vals[i] = local[pos[i]];
    }
    qsort(vals, (size_t) npos, sizeof(double), cmp_double_asc);

    for (i = 0; i < npos; i++) {
        if (i == 0 || vals[i] != vals[i - 1]) {
            vals[m++] = vals[i];
        }
    }
    for (i = 0; i < npos; i++) {
        double v = local[pos[i]];
        int lo = 0, hi = m - 1;
        while (lo < hi) {
            int mid = lo + (hi - lo) / 2;
            if (vals[mid] < v) {
                lo = mid + 1;
            } else {
                hi = mid;
            }
        }
        rank[i] = lo + 1;
    }
    for (i = 0; i < npos; i++) {
        out[pos[i]] = (double) rank[i] + maxg;
    }
}

SEXP C_update_membership(SEXP lon, SEXP lat, SEXP global_membership,
                         SEXP local_membership, SEXP indexes)
{
    SEXP out;
    R_xlen_t n, t;
    const double *x, *y, *glob, *local;
    double *g, *fin;
    double maxg, sum;
    int k, i, j;
    int *win, *oldpos, *newpos, *type2, *gof, *gstart, *gcount, *gcursor;
    int *members;
    double *gymin, *gymax;
    int n_old = 0, n_new = 0, n_type2 = 0, ngroups;
    size_t tsize, tmask;
    spotoroo_slot *table;

    lon = PROTECT(coerceVector(lon, REALSXP));
    lat = PROTECT(coerceVector(lat, REALSXP));
    global_membership = PROTECT(coerceVector(global_membership, REALSXP));
    local_membership = PROTECT(coerceVector(local_membership, REALSXP));
    indexes = PROTECT(coerceVector(indexes, INTSXP));

    n = XLENGTH(global_membership);
    if (XLENGTH(indexes) > INT_MAX) {
        UNPROTECT(5);
        error("the time window is too large");
    }
    k = (int) XLENGTH(indexes);

    if (XLENGTH(lon) != n || XLENGTH(lat) != n) {
        UNPROTECT(5);
        error("'lon' and 'lat' must have the same length as 'global_membership'");
    }
    /* The R implementation only ever indexes `local_membership` by positions
     * within the window, so a longer vector is accepted and the rest ignored. */
    if (XLENGTH(local_membership) < (R_xlen_t) k) {
        UNPROTECT(5);
        error("'local_membership' must be at least as long as 'indexes'");
    }

    out = PROTECT(duplicate(global_membership));
    g = REAL(out);

    if (k == 0) {
        UNPROTECT(6);
        return out;
    }
    if (n == 0) {
        UNPROTECT(6);
        error("'global_membership' is empty");
    }

    x = REAL(lon);
    y = REAL(lat);
    glob = REAL(global_membership);
    local = REAL(local_membership);

    win = (int *) R_alloc((size_t) k, sizeof(int));
    fin = (double *) R_alloc((size_t) k, sizeof(double));

    for (i = 0; i < k; i++) {
        int p = INTEGER(indexes)[i];
        if (p == NA_INTEGER || p < 1 || (R_xlen_t) p > n) {
            UNPROTECT(6);
            error("'indexes' contains an invalid hot spot index");
        }
        win[i] = p - 1;
        fin[i] = glob[win[i]];
    }

    maxg = glob[0];
    sum = 0.0;
    for (t = 1; t < n; t++) {
        if (glob[t] > maxg) maxg = glob[t];
    }
    for (i = 0; i < k; i++) {
        sum += fin[i];
        if (fin[i] == 0.0) {
            n_new++;
        } else {
            n_old++;
        }
    }

    /* No labelled hot spot in the window: every local cluster is new. */
    if (sum == 0.0) {
        int *all = (int *) R_alloc((size_t) k, sizeof(int));
        for (i = 0; i < k; i++) {
            all[i] = i;
        }
        rank_adjust(fin, all, k, local, maxg);
        for (i = 0; i < k; i++) {
            g[win[i]] = fin[i];
        }
        UNPROTECT(6);
        return out;
    }

    /* Everything in the window is already labelled. */
    if (n_new == 0) {
        UNPROTECT(6);
        return out;
    }

    oldpos = (int *) R_alloc((size_t) n_old, sizeof(int));
    newpos = (int *) R_alloc((size_t) n_new, sizeof(int));
    type2 = (int *) R_alloc((size_t) n_new, sizeof(int));
    {
        int o = 0, nw = 0;
        for (i = 0; i < k; i++) {
            if (fin[i] == 0.0) {
                newpos[nw++] = i;
            } else {
                oldpos[o++] = i;
            }
        }
    }

    /* Bucket the labelled hot spots by local cluster.  Within a group the
     * members stay in increasing window position, which is the order
     * which.min() sees, so ties resolve to the same hot spot. */
    tsize = next_power_of_two(2 * (size_t) (n_old + n_new) + 4);
    tmask = tsize - 1;
    table = (spotoroo_slot *) R_alloc(tsize, sizeof(spotoroo_slot));
    memset(table, 0, tsize * sizeof(spotoroo_slot));

    gof = (int *) R_alloc((size_t) n_old, sizeof(int));
    ngroups = 0;
    for (i = 0; i < n_old; i++) {
        spotoroo_slot *s = slot_find(table, tmask, local[oldpos[i]], 0, 0);
        if (s == NULL) {
            s = slot_find(table, tmask, local[oldpos[i]], 1, ngroups);
            ngroups++;
        }
        gof[i] = s->grp;
    }

    gstart = (int *) R_alloc((size_t) ngroups, sizeof(int));
    gcount = (int *) R_alloc((size_t) ngroups, sizeof(int));
    gcursor = (int *) R_alloc((size_t) ngroups, sizeof(int));
    members = (int *) R_alloc((size_t) n_old, sizeof(int));
    gymin = (double *) R_alloc((size_t) ngroups, sizeof(double));
    gymax = (double *) R_alloc((size_t) ngroups, sizeof(double));
    memset(gcount, 0, (size_t) ngroups * sizeof(int));

    for (i = 0; i < n_old; i++) {
        gcount[gof[i]]++;
    }
    {
        int run = 0;
        for (i = 0; i < ngroups; i++) {
            gstart[i] = run;
            gcursor[i] = run;
            run += gcount[i];
        }
    }
    for (i = 0; i < n_old; i++) {
        members[gcursor[gof[i]]++] = oldpos[i];
    }

    for (i = 0; i < ngroups; i++) {
        double lo = R_PosInf, hi = -R_PosInf;
        for (j = gstart[i]; j < gstart[i] + gcount[i]; j++) {
            double yy = y[win[members[j]]];
            if (yy < lo) lo = yy;
            if (yy > hi) hi = yy;
        }
        gymin[i] = lo;
        gymax[i] = hi;
    }

    for (i = 0; i < n_new; i++) {
        int q = newpos[i];
        spotoroo_slot *s = slot_find(table, tmask, local[q], 0, 0);
        int gi, best, first, last;
        double qx, qy, lo, hi, cos_mlat, best_s;

        if ((i % SPOTOROO_INTERRUPT_EVERY) == 0) {
            R_CheckUserInterrupt();
        }
        if (s == NULL) {
            type2[n_type2++] = q;
            continue;
        }
        gi = s->grp;
        qx = x[win[q]];
        qy = y[win[q]];

        /* geodist takes its cosine from the mid point of the latitudes of the
         * call -- here the query point together with its candidate list. */
        lo = gymin[gi];
        hi = gymax[gi];
        if (qy < lo) lo = qy;
        if (qy > hi) hi = qy;
        cos_mlat = cos(0.5 * ((hi * M_PI) / 180.0 + (lo * M_PI) / 180.0));

        first = gstart[gi];
        last = first + gcount[gi];
        best = members[first];
        best_s = R_PosInf;

        for (j = first; j < last; j++) {
            int p = members[j];
            double dx, dy, ss;

            dx = (qx - x[win[p]]) * SPOTOROO_METRES_EW * cos_mlat / 360.0;
            if (dx * dx >= best_s) {
                continue;
            }
            dy = (qy - y[win[p]]) * SPOTOROO_METRES_NS / 180.0;
            ss = dx * dx + dy * dy;
            if (ss < best_s) {
                best_s = ss;
                best = p;
            }
        }
        fin[q] = fin[best];
    }

    if (n_type2 > 0) {
        rank_adjust(fin, type2, n_type2, local, maxg);
    }

    for (i = 0; i < k; i++) {
        g[win[i]] = fin[i];
    }

    UNPROTECT(6);
    return out;
}
