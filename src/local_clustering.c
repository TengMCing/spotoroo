/*
 * Spatial single-linkage clustering of hot spots within a time window.
 *
 * This C implementation replaces the BFS previously implemented in
 * R/local_clustering.R. The clustering logic remains unchanged: each cluster
 * is a connected component of the graph in which two hot spots are connected
 * if they are no more than `adjDist` metres apart. Clusters are numbered in
 * the order of their first (lowest-indexed) member.
 *
 * The performance improvement comes from avoiding a full scan of the window
 * for every hot spot visited by the BFS. The previous implementation required
 * O(n^2) distance evaluations, where n is the number of hot spots in the
 * window. This implementation instead partitions the window into a square
 * grid with cell size `adjDist`. Each hot spot only needs to examine the 3 x 3
 * block of neighbouring cells, since any hot spot within `adjDist` must lie
 * in one of these cells. The computational cost therefore depends primarily
 * on local point density rather than the total number of hot spots.
 *
 * Distances are calculated using the same approximate formula as `geodist`,
 * with the cosine factor computed once per window. The `geodist` cheap measure
 * uses a single cosine factor per call, based on the midpoint of the latitude
 * range supplied. The previous implementation always passed the entire
 * window together with one of its own points when calculating distances.
 * Consequently, the latitude range, and therefore the cosine factor, was
 * always determined by the full window.
 */

#include <R.h>
#include <Rinternals.h>
#include <math.h>
#include <string.h>
#include <limits.h>

#include "spotoroo.h"

#define SPOTOROO_METRES_NS 20003930.0
#define SPOTOROO_METRES_EW 40007862.917

/* Largest dense grid we are prepared to allocate.  A window that is so sparse
 * that it needs more cells than this is cheaper to scan linearly. */
#define SPOTOROO_MAX_CELLS 1000000

/* Hot spots between interrupt checks. */
#define SPOTOROO_INTERRUPT_EVERY 8192

static int is_neighbour(double x1, double y1, double x2, double y2,
                        double cos_mlat, double tol)
{
    double dx = (x1 - x2) * SPOTOROO_METRES_EW * cos_mlat / 360.0;
    double dy;

    if (fabs(dx) > tol) {
        return 0;
    }
    dy = (y1 - y2) * SPOTOROO_METRES_NS / 180.0;
    if (fabs(dy) > tol) {
        return 0;
    }
    return sqrt(dx * dx + dy * dy) <= tol;
}

/* Plain BFS over all pairs: used when the grid would be unreasonably large. */
static void cluster_flat(const double *x, const double *y, R_xlen_t n,
                         double cos_mlat, double tol,
                         char *visited, int *queue, double *lab,
                         int *label)
{
    R_xlen_t i, q;
    int head, tail, current;

    for (i = 0; i < n; i++) {
        if (visited[i]) {
            continue;
        }
        current = ++(*label);
        visited[i] = 1;
        lab[i] = (double) current;
        queue[0] = (int) i;
        head = 0;
        tail = 1;

        while (head < tail) {
            int p = queue[head++];
            for (q = 0; q < n; q++) {
                if (visited[q]) {
                    continue;
                }
                if (is_neighbour(x[p], y[p], x[q], y[q], cos_mlat, tol)) {
                    visited[q] = 1;
                    lab[q] = (double) current;
                    queue[tail++] = (int) q;
                }
            }
        }
    }
}

/* BFS over a dense square grid of cells of side `adjDist`.
 * Returns 0 when the window is too large or too sparse for a grid, in which
 * case the caller falls back to cluster_flat(). */
static int cluster_grid(const double *x, const double *y, R_xlen_t n,
                        double cos_mlat, double tol,
                        double xmin, double xmax, double ymin, double ymax,
                        char *visited, int *queue, double *lab, int *label)
{
    double clat = tol * 180.0 / SPOTOROO_METRES_NS;
    double clon = (cos_mlat > 0.0)
                    ? tol * 360.0 / (SPOTOROO_METRES_EW * cos_mlat)
                    : 0.0;
    double cells;
    R_xlen_t i;
    int *ci, *cj, *cnt, *pos, *order;
    int maxci, maxcj, stride, ncell, k, head, tail, current;

    if (!(clat > 0.0) || !R_FINITE(clat) || !(clon > 0.0) || !R_FINITE(clon)) {
        return 0;
    }

    /* A hair more than adjDist per cell: round-off can then never place a
     * genuine neighbour two cells away. */
    clat *= 1.0 + 1e-9;
    clon *= 1.0 + 1e-9;

    if ((xmax - xmin) / clon > 1e6 || (ymax - ymin) / clat > 1e6) {
        return 0;
    }
    maxci = (int) floor((ymax - ymin) / clat) + 1;
    maxcj = (int) floor((xmax - xmin) / clon) + 1;
    stride = maxcj + 1;
    cells = (double) (maxci + 1) * (double) stride;
    if (cells > (double) SPOTOROO_MAX_CELLS) {
        return 0;
    }
    ncell = (int) cells;

    ci = (int *) R_alloc((size_t) n, sizeof(int));
    cj = (int *) R_alloc((size_t) n, sizeof(int));
    for (i = 0; i < n; i++) {
        ci[i] = (int) floor((y[i] - ymin) / clat);
        cj[i] = (int) floor((x[i] - xmin) / clon);
        if (ci[i] < 0) ci[i] = 0; else if (ci[i] > maxci) ci[i] = maxci;
        if (cj[i] < 0) cj[i] = 0; else if (cj[i] > maxcj) cj[i] = maxcj;
    }

    /* Counting sort the hot spots into their cells.  Afterwards the members
     * of cell c are order[pos[c] - cnt[c]] .. order[pos[c] - 1]. */
    cnt = (int *) R_alloc((size_t) ncell, sizeof(int));
    pos = (int *) R_alloc((size_t) ncell, sizeof(int));
    order = (int *) R_alloc((size_t) n, sizeof(int));
    memset(cnt, 0, (size_t) ncell * sizeof(int));
    for (i = 0; i < n; i++) {
        cnt[ci[i] * stride + cj[i]]++;
    }
    k = 0;
    for (i = 0; i < ncell; i++) {
        pos[i] = k;
        k += cnt[i];
    }
    for (i = 0; i < n; i++) {
        order[pos[ci[i] * stride + cj[i]]++] = (int) i;
    }

    for (i = 0; i < n; i++) {
        int di, dj;

        if ((i % SPOTOROO_INTERRUPT_EVERY) == 0) {
            R_CheckUserInterrupt();
        }
        if (visited[i]) {
            continue;
        }
        current = ++(*label);
        visited[i] = 1;
        lab[i] = (double) current;
        queue[0] = (int) i;
        head = 0;
        tail = 1;

        while (head < tail) {
            int p = queue[head++];
            int base_i = ci[p];
            int base_j = cj[p];

            for (di = -1; di <= 1; di++) {
                int a = base_i + di;
                if (a < 0 || a > maxci) {
                    continue;
                }
                for (dj = -1; dj <= 1; dj++) {
                    int b = base_j + dj;
                    int cell, s, e, t;

                    if (b < 0 || b > maxcj) {
                        continue;
                    }
                    cell = a * stride + b;
                    s = pos[cell] - cnt[cell];
                    e = pos[cell];
                    for (t = s; t < e; t++) {
                        int q = order[t];
                        if (visited[q]) {
                            continue;
                        }
                        if (is_neighbour(x[p], y[p], x[q], y[q],
                                         cos_mlat, tol)) {
                            visited[q] = 1;
                            lab[q] = (double) current;
                            queue[tail++] = q;
                        }
                    }
                }
            }
        }
    }
    return 1;
}

SEXP C_local_clustering(SEXP lon, SEXP lat, SEXP adjDist)
{
    SEXP out;
    R_xlen_t n, i;
    const double *x, *y;
    double tol, cos_mlat, xmin, xmax, ymin, ymax;
    double *lab;
    char *visited;
    int *queue, label = 0;

    lon = PROTECT(coerceVector(lon, REALSXP));
    lat = PROTECT(coerceVector(lat, REALSXP));

    n = XLENGTH(lon);
    if (XLENGTH(lat) != n) {
        UNPROTECT(2);
        error("'lon' and 'lat' must have the same length");
    }
    if (n > INT_MAX) {
        UNPROTECT(2);
        error("too many hot spots in the window (must be <= %d)", INT_MAX);
    }

    tol = asReal(adjDist);
    if (!R_FINITE(tol) || tol <= 0.0) {
        UNPROTECT(2);
        error("'adjDist' must be a single positive number");
    }

    out = PROTECT(allocVector(REALSXP, n));
    if (n == 0) {
        UNPROTECT(3);
        return out;
    }

    x = REAL(lon);
    y = REAL(lat);
    lab = REAL(out);

    if (n == 1) {
        lab[0] = 1.0;
        UNPROTECT(3);
        return out;
    }

    xmin = xmax = x[0];
    ymin = ymax = y[0];
    for (i = 1; i < n; i++) {
        if (x[i] < xmin) xmin = x[i]; else if (x[i] > xmax) xmax = x[i];
        if (y[i] < ymin) ymin = y[i]; else if (y[i] > ymax) ymax = y[i];
    }

    /* The cosine geodist would use for this window. */
    cos_mlat = cos(0.5 * ((ymax * M_PI) / 180.0 + (ymin * M_PI) / 180.0));

    visited = (char *) R_alloc((size_t) n, sizeof(char));
    memset(visited, 0, (size_t) n);
    queue = (int *) R_alloc((size_t) n, sizeof(int));

    if (!cluster_grid(x, y, n, cos_mlat, tol, xmin, xmax, ymin, ymax,
                      visited, queue, lab, &label)) {
        cluster_flat(x, y, n, cos_mlat, tol, visited, queue, lab, &label);
    }

    UNPROTECT(3);
    return out;
}
