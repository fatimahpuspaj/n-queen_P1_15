#include "nqueens.h"
#include <vector>
#include <string>
#include <utility>

using namespace std;

namespace {

typedef unsigned long long u64;

const int NW = 3;
const int MAXC = 192;                         
const unsigned long long MAX_BOARDS = 4000000ULL;  

inline int popc(u64 x) {
#if defined(__GNUC__) || defined(__clang__)
    return __builtin_popcountll(x);
#else
    int c = 0;
    while (x) { x &= x - 1; ++c; }
    return c;
#endif
}

inline int ctz64(u64 x) {
#if defined(__GNUC__) || defined(__clang__)
    return __builtin_ctzll(x);
#else
    int c = 0;
    while (!(x & 1ULL)) { x >>= 1; ++c; }
    return c;
#endif
}

struct Bits {
    u64 w[NW];
    Bits() { w[0] = w[1] = w[2] = 0; }
    void set(int i) { w[i >> 6] |= 1ULL << (i & 63); }
};

struct OpenSolver {
    int n;
    unsigned full;
    vector<int> col;
    vector<vector<pair<int, int> > >* out;
    bool mirror;

    void emit() {
        vector<pair<int, int> > b(n);
        for (int r = 0; r < n; ++r) b[r] = make_pair(r, col[r]);
        if (mirror) {
            vector<pair<int, int> > b2(b);
            for (int r = 0; r < n; ++r) b2[r].second = n - 1 - col[r];
            out->push_back(std::move(b));
            out->push_back(std::move(b2));
        } else {
            out->push_back(std::move(b));
        }
    }

    void rec(int r, unsigned cols, unsigned d1, unsigned d2) {
        if (r == n) { emit(); return; }
        unsigned avail = full & ~(cols | d1 | d2);
        while (avail) {
            unsigned bit = avail & (0u - avail);
            avail ^= bit;
            col[r] = ctz64(bit);
            rec(r + 1, cols | bit, ((d1 | bit) << 1) & full, (d2 | bit) >> 1);
        }
    }
};

struct CompSearch {
    int m;
    int best;
    vector<Bits> conf;     
    vector<Bits> comp;    
    vector<unsigned char> chosen;
    vector<unsigned char> out;
    size_t count;

    void record() {
        int sz = (int)chosen.size();
        if (sz > best) { best = sz; out.clear(); count = 0; }
        if (sz == best) { out.insert(out.end(), chosen.begin(), chosen.end()); ++count; }
    }

    int heuristic(int iters) {
        vector<int> cnt(m, 0), tabu(m, 0);
        Bits S;
        int size = 0;
        Bits A;
        for (int i = 0; i < m; ++i) A.set(i);
       
        while (A.w[0] | A.w[1] | A.w[2]) {
            int bv = -1, bd = 1 << 30;
            for (int k = 0; k < NW; ++k) {
                u64 bits = A.w[k];
                while (bits) {
                    int v = (k << 6) + ctz64(bits);
                    bits &= bits - 1;
                    int d = popc(conf[v].w[0] & A.w[0]) + popc(conf[v].w[1] & A.w[1]) +
                            popc(conf[v].w[2] & A.w[2]);
                    if (d < bd) { bd = d; bv = v; }
                }
            }
            S.set(bv);
            ++size;
            for (int k = 0; k < NW; ++k) A.w[k] &= ~conf[bv].w[k];
        }
        for (int v = 0; v < m; ++v) {
            int c = popc(conf[v].w[0] & S.w[0]) + popc(conf[v].w[1] & S.w[1]) + popc(conf[v].w[2] & S.w[2]);
            cnt[v] = c;
        }
        int bestSize = size;
        unsigned long long rng = 88172645463325252ULL;
        for (int it = 1; it <= iters; ++it) {
            rng ^= rng << 13; rng ^= rng >> 7; rng ^= rng << 17;
            int lim = ((rng >> 40) & 7) == 0 ? 2 : 1;
            int start = (int)((rng >> 8) % (unsigned long long)m);
            int v = -1;
            for (int t = 0; t < m; ++t) {
                int u = start + t; if (u >= m) u -= m;
                if (((S.w[u >> 6] >> (u & 63)) & 1ULL) || cnt[u] > lim || cnt[u] == 0 || tabu[u] > it) continue;
                v = u; break;
            }
            if (v < 0) continue;
            
            u64 rem[NW] = { conf[v].w[0] & S.w[0], conf[v].w[1] & S.w[1], conf[v].w[2] & S.w[2] };
            int removed[4]; int nr = 0;
            for (int k = 0; k < NW; ++k) {
                u64 bits = rem[k];
                while (bits) {
                    int x = (k << 6) + ctz64(bits);
                    bits &= bits - 1;
                    removed[nr++] = x;
                    S.w[x >> 6] &= ~(1ULL << (x & 63));
                    --size;
                    tabu[x] = it + 4 + (int)((rng >> 20) & 3);
                    for (int kk = 0; kk < NW; ++kk) {
                        u64 nb = conf[x].w[kk];
                        while (nb) { int y = (kk << 6) + ctz64(nb); nb &= nb - 1; --cnt[y]; }
                    }
                }
            }
            
            S.set(v); ++size;
            for (int kk = 0; kk < NW; ++kk) {
                u64 nb = conf[v].w[kk];
                while (nb) { int y = (kk << 6) + ctz64(nb); nb &= nb - 1; ++cnt[y]; }
            }
          
            for (int r = 0; r < nr; ++r) {
                for (int kk = 0; kk < NW; ++kk) {
                    u64 nb = conf[removed[r]].w[kk];
                    while (nb) {
                        int y = (kk << 6) + ctz64(nb); nb &= nb - 1;
                        if (((S.w[y >> 6] >> (y & 63)) & 1ULL) || cnt[y] != 0 || tabu[y] > it) continue;
                        S.set(y); ++size;
                        for (int k3 = 0; k3 < NW; ++k3) {
                            u64 n2 = conf[y].w[k3];
                            while (n2) { int z = (k3 << 6) + ctz64(n2); n2 &= n2 - 1; ++cnt[z]; }
                        }
                    }
                }
            }
            if (size > bestSize) bestSize = size;
        }
        return bestSize;
    }

    void expand(Bits P, int cur) {
        unsigned char order[MAXC];
        unsigned char col[MAXC];
        int cnt = 0, k = 0;
        int kmin = best - cur;
        Bits Q = P;
        while (Q.w[0] | Q.w[1] | Q.w[2]) {
            ++k;
            Bits R = Q;
            while (R.w[0] | R.w[1] | R.w[2]) {
                int v = R.w[0] ? ctz64(R.w[0]) : (R.w[1] ? 64 + ctz64(R.w[1]) : 128 + ctz64(R.w[2]));
                u64 bit = 1ULL << (v & 63);
                int wi = v >> 6;
                Q.w[wi] &= ~bit;
                R.w[wi] &= ~bit;
                R.w[0] &= conf[v].w[0];
                R.w[1] &= conf[v].w[1];
                R.w[2] &= conf[v].w[2];
                if (k >= kmin) { order[cnt] = (unsigned char)v; col[cnt] = (unsigned char)k; ++cnt; }
            }
        }
        for (int i = cnt - 1; i >= 0; --i) {
            if (cur + col[i] < best) return;
            int v = order[i];
            Bits np;
            np.w[0] = P.w[0] & comp[v].w[0];
            np.w[1] = P.w[1] & comp[v].w[1];
            np.w[2] = P.w[2] & comp[v].w[2];
            chosen.push_back((unsigned char)v);
            if (np.w[0] | np.w[1] | np.w[2]) expand(np, cur + 1);
            else record();
            chosen.pop_back();
            P.w[v >> 6] &= ~(1ULL << (v & 63));
        }
    }
};

void buildConf(const vector<int>& cells, const vector<int>& segId, int N2, int nextSeg,
               vector<Bits>& conf) {
    int m = (int)cells.size();
    vector<Bits> sb(nextSeg);
    for (int i = 0; i < m; ++i)
        for (int d = 0; d < 4; ++d) sb[segId[d * N2 + cells[i]]].set(i);
    conf.assign(m, Bits());
    for (int i = 0; i < m; ++i)
        for (int d = 0; d < 4; ++d) {
            const Bits& x = sb[segId[d * N2 + cells[i]]];
            for (int k = 0; k < NW; ++k) conf[i].w[k] |= x.w[k];
        }
}

struct CompResult {
    int k;
    size_t count;
    vector<pair<int, int> > flat;
};

int findRoot(vector<int>& p, int x) {
    while (p[x] != x) { p[x] = p[p[x]]; x = p[x]; }
    return x;
}

}  // namespace

vector<vector<pair<int, int> > > solveWalled(int n, const vector<string>& grid) {
    vector<vector<pair<int, int> > > result;
    if (n <= 0 || n > 13 || (int)grid.size() != n) return result;
    const int N2 = n * n;

    vector<char> wall(N2, 0);
    int walls = 0;
    for (int r = 0; r < n; ++r) {
        if ((int)grid[r].size() != n) return result;
        for (int c = 0; c < n; ++c) {
            if (grid[r][c] == 'W') { wall[r * n + c] = 1; ++walls; }
        }
    }
    
    if (walls == 0 && n >= 4) {
        OpenSolver os;
        os.n = n;
        os.full = (1u << n) - 1u;
        os.col.assign(n, 0);
        os.out = &result;
        for (int c = 0; c < (n + 1) / 2; ++c) {
            unsigned bit = 1u << c;
            os.mirror = (2 * c + 1 != n);
            os.col[0] = c;
            os.rec(1, bit, (bit << 1) & os.full, bit >> 1);
        }
        return result;
    }

    static const int DR[4] = {0, 1, 1, 1};
    static const int DC[4] = {1, 0, 1, -1};

    vector<int> segId(4 * N2, -1);
    vector<int> parent(N2);
    for (int i = 0; i < N2; ++i) parent[i] = i;
    int nextSeg = 0;

    for (int r = 0; r < n; ++r) {
        for (int c = 0; c < n; ++c) {
            int id = r * n + c;
            if (wall[id]) continue;
            for (int d = 0; d < 4; ++d) {
                int qr = r - DR[d], qc = c - DC[d];
                int sid;
                if (qr >= 0 && qc >= 0 && qc < n && !wall[qr * n + qc]) {
                    int prev = qr * n + qc;
                    sid = segId[d * N2 + prev];
                    int a = findRoot(parent, id), b = findRoot(parent, prev);
                    if (a != b) parent[a] = b;
                } else {
                    sid = nextSeg++;
                }
                segId[d * N2 + id] = sid;
            }
        }
    }

    vector<int> compOf(N2, -1);
    vector<vector<int> > comps;
    for (int id = 0; id < N2; ++id) {
        if (wall[id]) continue;
        int rt = findRoot(parent, id);
        if (compOf[rt] < 0) { compOf[rt] = (int)comps.size(); comps.push_back(vector<int>()); }
        comps[compOf[rt]].push_back(id);
    }

    vector<pair<int, int> > fixedQ;      
    vector<CompResult> multi;           

    for (size_t ci = 0; ci < comps.size(); ++ci) {
        int m = (int)comps[ci].size();
        if (m == 1) {
            fixedQ.push_back(make_pair(comps[ci][0] / n, comps[ci][0] % n));
            continue;
        }

        vector<int> cells = comps[ci];   
        CompSearch cs;
        cs.m = m;
        buildConf(cells, segId, N2, nextSeg, cs.conf);
        if (walls > 3)
        {
         
            vector<int> deg(m), pos(m), perm(m);
            vector<char> gone(m, 0);
            for (int i = 0; i < m; ++i) deg[i] = m - (popc(cs.conf[i].w[0]) + popc(cs.conf[i].w[1]) + popc(cs.conf[i].w[2]));
            for (int p = m - 1; p >= 0; --p) {
                int v = -1;
                for (int i = 0; i < m; ++i) if (!gone[i] && (v < 0 || deg[i] < deg[v])) v = i;
                gone[v] = 1;
                perm[p] = v;
                for (int i = 0; i < m; ++i)
                    if (!gone[i] && !((cs.conf[v].w[i >> 6] >> (i & 63)) & 1ULL)) --deg[i];
            }
            vector<int> nc(m);
            for (int p = 0; p < m; ++p) nc[p] = cells[perm[p]];
            cells = nc;
            buildConf(cells, segId, N2, nextSeg, cs.conf);
        }
        Bits all;
        for (int i = 0; i < m; ++i) all.set(i);
        cs.comp.assign(m, Bits());
        for (int i = 0; i < m; ++i)
            for (int k = 0; k < NW; ++k) cs.comp[i].w[k] = all.w[k] & ~cs.conf[i].w[k];
        cs.best = cs.heuristic(m * 10);
        cs.count = 0;
        cs.expand(all, 0);
        const int k = cs.best;
        const size_t cntSol = cs.count;
        const vector<unsigned char>& co = cs.out;
        if (cntSol == 1) {
            for (int j = 0; j < k; ++j) {
                int g = cells[co[j]];
                fixedQ.push_back(make_pair(g / n, g % n));
            }
            continue;
        }
        CompResult cr;
        cr.k = k;
        cr.count = cntSol;
        cr.flat.reserve(cntSol * k);
        for (size_t j = 0; j < co.size(); ++j) {
            int g = cells[co[j]];
            cr.flat.push_back(make_pair(g / n, g % n));
        }
        multi.push_back(cr);
    }

    unsigned long long total = 1;
    size_t K = fixedQ.size();
    for (size_t i = 0; i < multi.size(); ++i) {
        if (total > MAX_BOARDS / multi[i].count) return result;  
        total *= multi[i].count;
        K += multi[i].k;
    }

    result.reserve((size_t)total);
    vector<size_t> idx(multi.size(), 0);
    for (unsigned long long t = 0; t < total; ++t) {
        vector<pair<int, int> > b;
        b.reserve(K);
        b.insert(b.end(), fixedQ.begin(), fixedQ.end());
        for (size_t i = 0; i < multi.size(); ++i) {
            size_t off = idx[i] * (size_t)multi[i].k;
            b.insert(b.end(), multi[i].flat.begin() + off,
                     multi[i].flat.begin() + off + multi[i].k);
        }
        result.push_back(std::move(b));
        for (size_t i = 0; i < multi.size(); ++i) {
            if (++idx[i] < multi[i].count) break;
            idx[i] = 0;
        }
    }
    return result;
}