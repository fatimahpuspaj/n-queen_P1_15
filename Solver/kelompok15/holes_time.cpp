#include "nqueens.h"
#include <cstddef>
#include <string>
#include <vector>

namespace {

const int MINN = 4;
const int MAXN = 12;

struct HoleSolver {
    int n;
    unsigned full;
    unsigned ok[MAXN];    
    unsigned real[MAXN]; 
    unsigned must[MAXN];  
    int cur[MAXN];
    int mode;         
    unsigned char tz[32];
    unsigned char gm[MAXN][MAXN];
    unsigned leafAl;     
    std::vector<std::vector<int>>* out;

    inline int ctz(unsigned bit) const { return tz[(bit * 0x077CB531u) >> 27]; }

    void initTz() {
        for (int i = 0; i < 32; ++i) tz[i] = 0;
        for (int k = 0; k < n; ++k) tz[((1u << k) * 0x077CB531u) >> 27] = (unsigned char)k;
    }

    void initGm() {
        for (int r = 0; r < n; ++r) {
            for (int c = 0; c < n; ++c) {
                int rr = n - 1 - r, cc = n - 1 - c;
                int tr_[8] = {r, r, rr, rr, c, cc, c, cc};
                int tc_[8] = {c, cc, c, cc, r, rr, rr, r};
                unsigned m = 0;
                for (int g = 0; g < 8; ++g)
                    if ((real[tr_[g]] >> tc_[g]) & 1u) m |= (1u << g);
                gm[r][c] = (unsigned char)m;
            }
        }
    }

    bool computeMust() {
        for (int r = 0; r < n; ++r) must[r] = 0;
        for (int c = 0; c < n; ++c) {
            int L = -1;
            for (int r = 0; r < n; ++r)
                if ((ok[r] >> c) & 1u) L = r;
            if (L < 0) return false;
            must[L] |= (1u << c);
        }
        return true;
    }

    inline void push(const int* s) { out->emplace_back(s, s + n); }

    void emitD4() {
        int im[7][MAXN];
        for (int r = 0; r < n; ++r) {
            int c = cur[r], rr = n - 1 - r, cc = n - 1 - c;
            im[0][r] = cc;
            im[1][rr] = c;
            im[2][rr] = cc;
            im[3][c] = r;
            im[4][cc] = rr;
            im[5][c] = rr;
            im[6][cc] = r;
        }
        bool sym = false;
        for (int k = 0; k < 7; ++k) {
            int i = 0;
            while (i < n && im[k][i] == cur[i]) ++i;
            if (i == n) { sym = true; continue; }
            if (im[k][i] < cur[i]) return;
        }
        const unsigned al = leafAl;
        if (!sym) {
            if (al & 1u) push(cur);
            for (int k = 0; k < 7; ++k)
                if ((al >> (k + 1)) & 1u) push(im[k]);
            return;
        }
        const int* kept[8];
        int nk = 0;
        if (al & 1u) push(cur);
        kept[nk++] = cur;
        for (int k = 0; k < 7; ++k) {
            bool dup = false;
            for (int j = 0; j < nk && !dup; ++j) {
                int i = 0;
                while (i < n && kept[j][i] == im[k][i]) ++i;
                dup = (i == n);
            }
            if (!dup) {
                kept[nk++] = im[k];
                if ((al >> (k + 1)) & 1u) push(im[k]);
            }
        }
    }

    inline void emit() {
        if (mode == 0) {
            out->emplace_back(cur, cur + n);
        } else if (mode == 1) {
            out->emplace_back(cur, cur + n);
            int m[MAXN];
            for (int i = 0; i < n; ++i) m[i] = n - 1 - cur[i];
            out->emplace_back(m, m + n);
        } else {
            emitD4();
        }
    }

    template <bool F>
    void dfs(int r, unsigned cols, unsigned ld, unsigned rd, unsigned avail, unsigned al) {
        if (r == n - 3) {
            do {
                unsigned bit = avail & (0u - avail);
                avail ^= bit;
                unsigned c1 = cols | bit;
                unsigned l1 = ((ld | bit) << 1) & full;
                unsigned r1 = (rd | bit) >> 1;
                if ((c1 & must[r]) != must[r]) continue;
                unsigned a2 = ok[n - 2] & ~(c1 | l1 | r1);
                if (!a2) continue;
                const int k1 = ctz(bit);
                unsigned al1 = al;
                if (F) {
                    al1 = al & gm[r][k1];
                    if (!al1) continue;
                }
                cur[r] = k1;
                const unsigned okLast = ok[n - 1];
                do {
                    unsigned b2 = a2 & (0u - a2);
                    a2 ^= b2;
                    if (((c1 | b2) & must[n - 2]) != must[n - 2]) continue;
                    unsigned last = okLast & ~((c1 | b2) | (((l1 | b2) << 1) & full) | ((r1 | b2) >> 1));
                    if (!last) continue;
                    const int k2 = ctz(b2);
                    unsigned al2 = al1;
                    if (F) {
                        al2 = al1 & gm[n - 2][k2];
                        if (!al2) continue;
                    }
                    cur[n - 2] = k2;
                    do {
                        unsigned b3 = last & (0u - last);
                        last ^= b3;
                        const int k3 = ctz(b3);
                        unsigned al3 = al2;
                        if (F) {
                            al3 = al2 & gm[n - 1][k3];
                            if (!al3) continue;
                        }
                        cur[n - 1] = k3;
                        leafAl = al3;
                        emit();
                    } while (last);
                } while (a2);
            } while (avail);
            return;
        }
        do {
            unsigned bit = avail & (0u - avail);
            avail ^= bit;
            unsigned nc = cols | bit;
            unsigned nl = ((ld | bit) << 1) & full;
            unsigned nr = (rd | bit) >> 1;
            if ((nc & must[r]) != must[r]) continue;
            unsigned na = ok[r + 1] & ~(nc | nl | nr);
            if (!na) continue;
            const int k = ctz(bit);
            unsigned nal = al;
            if (F) {
                nal = al & gm[r][k];
                if (!nal) continue;
            }
            cur[r] = k;
            dfs<F>(r + 1, nc, nl, nr, na, nal);
        } while (avail);
    }

    void rootMirror() {
        const int half = n / 2;
        const unsigned leftMask = (1u << half) - 1u;
        unsigned a0 = ok[0];
        unsigned left = a0 & leftMask;
        while (left) {
            unsigned bit = left & (0u - left);
            left ^= bit;
            unsigned nl = (bit << 1) & full, nr = bit >> 1;
            unsigned na = ok[1] & ~(bit | nl | nr);
            if (!na) continue;
            cur[0] = ctz(bit);
            dfs<false>(1, bit, nl, nr, na, 0xFFu);
        }
        if ((n & 1) && ((a0 >> half) & 1u)) {
            unsigned bit = 1u << half;
            unsigned nl = (bit << 1) & full, nr = bit >> 1;
            unsigned a1 = ok[1] & ~(bit | nl | nr) & leftMask;
            cur[0] = half;
            while (a1) {
                unsigned b1 = a1 & (0u - a1);
                a1 ^= b1;
                unsigned c2 = bit | b1;
                unsigned l2 = ((nl | b1) << 1) & full;
                unsigned r2 = (nr | b1) >> 1;
                unsigned na = ok[2] & ~(c2 | l2 | r2);
                if (!na) continue;
                cur[1] = ctz(b1);
                dfs<false>(2, c2, l2, r2, na, 0xFFu);
            }
        }
    }

    template <bool F>
    void rootD4(const unsigned* base) {
        const unsigned edge = 1u | (1u << (n - 1));
        for (int a = 0; a <= (n - 1) / 2; ++a) {
            if ((n & 1) && a == (n - 1) / 2) break;
            if (!((base[0] >> a) & 1u)) continue;
            bool dead = false;
            for (int r = 0; r < n; ++r) {
                unsigned m = base[r];
                if (a > 0) {
                    if (r < a || r > n - 1 - a) m &= ~edge;
                    if (r == n - 1) m &= (((1u << (n - a)) - 1u) & ~((1u << a) - 1u));
                }
                if (!m) { dead = true; break; }
                ok[r] = m;
            }
            if (dead || !computeMust()) continue;
            unsigned bit = 1u << a;
            unsigned nl = (bit << 1) & full, nr = bit >> 1;
            unsigned na = ok[1] & ~(bit | nl | nr);
            if (!na) continue;
            unsigned al0 = 0xFFu;
            if (F) {
                al0 = gm[0][a];
                if (!al0) continue;
            }
            cur[0] = a;
            dfs<F>(1, bit, nl, nr, na, al0);
        }
    }
};

}  // namespace

std::vector<std::vector<int>> solveHoles(int n, const std::vector<std::string>& grid) {
    std::vector<std::vector<int>> result;
    if (n < MINN || n > MAXN) return result;
    if (grid.size() != (std::size_t)n) return result;
    for (int r = 0; r < n; ++r)
        if (grid[r].size() != (std::size_t)n) return result;

    HoleSolver s;
    s.n = n;
    s.full = (1u << n) - 1u;
    s.out = &result;
    s.mode = 0;
    s.initTz();

    int holes = 0;
    for (int r = 0; r < n; ++r) {
        unsigned m = 0;
        for (int c = 0; c < n; ++c) {
            if (grid[r][c] != 'H') m |= (1u << c);
            else ++holes;
        }
        if (m == 0) return result;
        s.real[r] = m;
        s.ok[r] = m;
    }
    if (!s.computeMust()) return result;

    bool mir = true, flip = true, tr = true;
    for (int r = 0; r < n; ++r) {
        for (int c = 0; c < n; ++c) {
            unsigned v = (s.real[r] >> c) & 1u;
            if (v != ((s.real[r] >> (n - 1 - c)) & 1u)) mir = false;
            if (v != ((s.real[n - 1 - r] >> c) & 1u)) flip = false;
            if (v != ((s.real[c] >> r) & 1u)) tr = false;
        }
    }

    int pick;
    if (mir && flip && tr) pick = 2;                  
    else if (mir) pick = (2 * holes < n) ? 3 : 1;     
    else pick = (2 * holes <= 3 * n) ? 3 : 0;        
    s.mode = pick;
    if (pick == 2) {
        s.rootD4<false>(s.real);
    } else if (pick == 3) {
        unsigned all[MAXN];
        for (int r = 0; r < n; ++r) all[r] = s.full;
        s.initGm();
        s.rootD4<true>(all);
    } else if (pick == 1) {
        s.rootMirror();
    } else {
        s.dfs<false>(0, 0u, 0u, 0u, s.ok[0], 0xFFu);
    }
    return result;
}