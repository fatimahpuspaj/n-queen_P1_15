#include "nqueens.h"
#include <vector>
#include <string>

using namespace std;

namespace {

const int MAXN = 16;

struct Solver {
    int n;
    unsigned full, lim0;
    bool prune, mirror;
    unsigned ok[MAXN];
    int cur[MAXN];
    vector<vector<int>>* out;

    void emit() {
        out->emplace_back(cur, cur + n);
        if (mirror) {
            int t[MAXN];
            for (int i = 0; i < n; ++i) t[i] = n - 1 - cur[i];
            out->emplace_back(t, t + n);
        }
    }

    unsigned long long count(int r, unsigned cols, unsigned ld, unsigned rd) {
        unsigned avail = ok[r] & ~(cols | ld | rd);
        if (r == 0) avail &= lim0;
        if (r == n - 1) return (unsigned long long)__builtin_popcount(avail);
        unsigned long long total = 0;
        while (avail) {
            unsigned bit = avail & (0u - avail);
            avail ^= bit;
            unsigned nc = cols | bit;
            unsigned nl = ((ld | bit) << 1) & full;
            unsigned nr = (rd | bit) >> 1;
            if (prune) {
                bool dead = false;
                unsigned l = nl, q = nr;
                for (int k = r + 2; k < n; ++k) {
                    l = (l << 1) & full;
                    q >>= 1;
                    if (!(ok[k] & ~(nc | l | q))) { dead = true; break; }
                }
                if (dead) continue;
            }
            total += count(r + 1, nc, nl, nr);
        }
        return total;
    }

    void dfs(int r, unsigned cols, unsigned ld, unsigned rd) {
        unsigned avail = ok[r] & ~(cols | ld | rd);
        if (r == 0) avail &= lim0;
        if (r == n - 1) {
            while (avail) {
                unsigned bit = avail & (0u - avail);
                avail ^= bit;
                cur[r] = __builtin_ctz(bit);
                emit();
            }
            return;
        }
        while (avail) {
            unsigned bit = avail & (0u - avail);
            avail ^= bit;
            cur[r] = __builtin_ctz(bit);
            unsigned nc = cols | bit;
            unsigned nl = ((ld | bit) << 1) & full;
            unsigned nr = (rd | bit) >> 1;
            if (prune) {
                bool dead = false;
                unsigned l = nl, q = nr;
                for (int k = r + 2; k < n; ++k) {
                    l = (l << 1) & full;
                    q >>= 1;
                    if (!(ok[k] & ~(nc | l | q))) { dead = true; break; }
                }
                if (dead) continue;
            }
            dfs(r + 1, nc, nl, nr);
        }
    }
};

}  // namespace

vector<vector<int>> solveHoles(int n, const vector<string>& grid) {
    vector<vector<int>> result;
    if (n <= 0 || n > MAXN) return result;

    Solver s;
    s.n = n;
    s.full = (1u << n) - 1u;
    s.out = &result;
    s.prune = false;
    bool sym = true;
    for (int r = 0; r < n; ++r) {
        unsigned m = 0, rev = 0;
        for (int c = 0; c < n; ++c) {
            if (grid[r][c] != 'H') { m |= 1u << c; rev |= 1u << (n - 1 - c); }
            else s.prune = true;
        }
        if (m == 0) return result;
        if (m != rev) sym = false;
        s.ok[r] = m;
    }

    unsigned long long total = 0;
    if (sym && n >= 2) {
        s.lim0 = (1u << (n / 2)) - 1u;
        total = 2 * s.count(0, 0u, 0u, 0u);
        if (n & 1) {
            s.lim0 = 1u << (n / 2);
            total += s.count(0, 0u, 0u, 0u);
        }
    } else {
        s.lim0 = s.full;
        total = s.count(0, 0u, 0u, 0u);
    }
    if (total == 0) return result;
    result.reserve((size_t)total);

    if (sym && n >= 2) {
        s.mirror = true;
        s.lim0 = (1u << (n / 2)) - 1u;
        s.dfs(0, 0u, 0u, 0u);
        if (n & 1) {
            s.mirror = false;
            s.lim0 = 1u << (n / 2);
            s.dfs(0, 0u, 0u, 0u);
        }
    } else {
        s.mirror = false;
        s.lim0 = s.full;
        s.dfs(0, 0u, 0u, 0u);
    }
    return result;
}