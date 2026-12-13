#include <vector>
#include <string>
#include <utility>
#include "nqueens.h"

constexpr int MAXN = 16;
constexpr int MAXC = MAXN * MAXN;

struct Solver {
    int n, N;

    short id[4][MAXC];
    unsigned char occ[4][MAXC];

    int segCnt[4];
    int rowRem[MAXC + 1];

    int cnt[4][MAXC];
    int fl[MAXC];
    unsigned char cov[MAXC];

    int q[MAXC];

    int phase, bestK, K;

    std::vector<std::vector<std::pair<int, int>>>* output;

    void build(const std::vector<std::string>& g) {
        const int dr[4] = {0, -1, -1, -1};
        const int dc[4] = {-1, 0, -1, 1};

        N = n * n;

        for (int t = 0; t < 4; t++) {
            segCnt[t] = 0;

            for (int i = 0; i < MAXC; i++) {
                occ[t][i] = 0;
                id[t][i] = -1;
            }
        }

        for (int i = 0; i <= MAXC; i++) {
            rowRem[i] = 0;
        }

        int lastIdx[MAXC];

        for (int i = 0; i < MAXC; i++) {
            lastIdx[i] = 0;
        }

        for (int r = 0; r < n; r++) {
            for (int c = 0; c < n; c++) {
                int p = r * n + c;

                if (g[r][c] == 'W') {
                    continue;
                }

                for (int t = 0; t < 4; t++) {
                    int pr = r + dr[t];
                    int pc = c + dc[t];

                    short s;

                    if (pr >= 0 && pc >= 0 && pc < n &&
                        g[pr][pc] != 'W') {

                        s = id[t][pr * n + pc];

                    } else {
                        s = static_cast<short>(segCnt[t]++);
                    }

                    id[t][p] = s;

                    if (t == 0) {
                        lastIdx[s] = p;
                    }
                }
            }
        }

        for (int s = 0; s < segCnt[0]; s++) {
            rowRem[lastIdx[s]]++;
        }

        for (int p = N - 1; p >= 0; p--) {
            rowRem[p] += rowRem[p + 1];
        }
    }

    int coverBound(int pos, int useful) {
        for (int t = 0; t < 4; t++) {
            for (int s = 0; s < segCnt[t]; s++) {
                cnt[t][s] = 0;
            }
        }

        int nf = 0;

        for (int p = pos; p < N; p++) {
            short x0 = id[0][p];

            if (x0 < 0) {
                continue;
            }

            short x1 = id[1][p];
            short x2 = id[2][p];
            short x3 = id[3][p];

            if (occ[0][x0] || occ[1][x1] ||
                occ[2][x2] || occ[3][x3]) {
                continue;
            }

            fl[nf] = p;
            cov[nf] = 0;
            nf++;

            cnt[0][x0]++;
            cnt[1][x1]++;
            cnt[2][x2]++;
            cnt[3][x3]++;
        }

        int amin = nf;

        for (int t = 0; t < 4; t++) {
            int a = 0;

            for (int s = 0; s < segCnt[t]; s++) {
                if (cnt[t][s] > 0) {
                    a++;
                }
            }

            if (a < amin) {
                amin = a;
            }
        }

        if (amin < useful) {
            return amin;
        }

        int remaining = nf;
        int picks = 0;

        while (remaining > 0) {
            if (picks >= useful) {
                return amin;
            }

            int bt = 0;
            int bs = 0;
            int bc = 0;

            for (int t = 0; t < 4; t++) {
                for (int s = 0; s < segCnt[t]; s++) {
                    if (cnt[t][s] > bc) {
                        bc = cnt[t][s];
                        bt = t;
                        bs = s;
                    }
                }
            }

            picks++;

            for (int i = 0; i < nf; i++) {
                if (cov[i]) {
                    continue;
                }

                int p = fl[i];

                if (id[bt][p] != bs) {
                    continue;
                }

                cov[i] = 1;
                remaining--;

                for (int t = 0; t < 4; t++) {
                    cnt[t][id[t][p]]--;
                }
            }
        }

        return picks < amin ? picks : amin;
    }

    void saveSolution() {
        output->emplace_back();

        std::vector<std::pair<int, int>>& board =
            output->back();

        board.reserve(K);

        for (int i = 0; i < K; i++) {
            int p = q[i];

            board.emplace_back(p / n, p % n);
        }
    }

    void dfs(int pos, int cur, int b) {
        if (phase == 1 && cur == K) {
            saveSolution();
            return;
        }

        if (pos == N) {
            if (phase == 0 && cur > bestK) {
                bestK = cur;
            }

            return;
        }

        int need = (phase == 0) ? bestK + 1 : K;

        if (pos % n == 0) {
            b = coverBound(pos, need - cur);
        }

        short s0 = id[0][pos];

        int ub = rowRem[pos];

        if (s0 >= 0 && occ[0][s0]) {
            ub--;
        }

        if (b < ub) {
            ub = b;
        }

        if (cur + ub < need) {
            return;
        }

        if (ub == 0) {
            if (phase == 0 && cur > bestK) {
                bestK = cur;
            }

            return;
        }

        if (s0 >= 0) {
            short s1 = id[1][pos];
            short s2 = id[2][pos];
            short s3 = id[3][pos];

            if (!occ[0][s0] &&
                !occ[1][s1] &&
                !occ[2][s2] &&
                !occ[3][s3]) {

                occ[0][s0] = 1;
                occ[1][s1] = 1;
                occ[2][s2] = 1;
                occ[3][s3] = 1;

                q[cur] = pos;

                dfs(pos + 1, cur + 1, b);

                occ[0][s0] = 0;
                occ[1][s1] = 0;
                occ[2][s2] = 0;
                occ[3][s3] = 0;
            }
        }

        dfs(pos + 1, cur, b);
    }
};

std::vector<std::vector<std::pair<int, int>>> solveWalled(
    int n,
    const std::vector<std::string>& grid
) {
    std::vector<std::vector<std::pair<int, int>>> result;

    if (n < 4 || n > 12 ||
        static_cast<int>(grid.size()) != n) {
        return result;
    }

    for (int r = 0; r < n; r++) {
        if (static_cast<int>(grid[r].size()) != n) {
            return result;
        }

        for (int c = 0; c < n; c++) {
            if (grid[r][c] != '.' && grid[r][c] != 'W') {
                return result;
            }
        }
    }

    Solver sv;

    sv.n = n;
    sv.output = &result;

    sv.build(grid);

    sv.bestK = -1;
    sv.K = 0;

    sv.phase = 0;
    sv.dfs(0, 0, 0);

    sv.K = sv.bestK;

    sv.phase = 1;
    sv.dfs(0, 0, 0);

    return result;
}
