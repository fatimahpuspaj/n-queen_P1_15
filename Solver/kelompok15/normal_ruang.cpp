#include <vector>
#include "nqueens.h"

using namespace std;

namespace {
    void backtrack(int row, int n, int full_mask, int cols, int diag1, int diag2,
                   int* cur, vector<vector<int>>& all_solutions, bool mirror) {
        if (row == n) {
            all_solutions.emplace_back(cur, cur + n);
            if (mirror) {
                vector<int> sym(n);
                for (int i = 0; i < n; ++i) sym[i] = n - 1 - cur[i];
                all_solutions.push_back(move(sym));
            }
            return;
        }

        int avail = full_mask & ~(cols | diag1 | diag2);
        while (avail) {
            int bit = avail & -avail;
            avail -= bit;
            cur[row] = __builtin_ctz(bit);
            backtrack(row + 1, n, full_mask, cols | bit, (diag1 | bit) << 1, (diag2 | bit) >> 1, cur, all_solutions, mirror);
        }
    }
}

vector<vector<int>> solveNQueens(int n) {
    vector<vector<int>> all_solutions;
    if (n <= 0) return all_solutions;
    if (n == 1) return {{0}};

    static constexpr int SOL_COUNT[] = {0, 1, 0, 0, 2, 10, 4, 40, 92, 352, 724, 2680, 14200};
    if (n <= 12) all_solutions.reserve(SOL_COUNT[n]);

    int cur[16];
    int full_mask = (1 << n) - 1;
    int half = n >> 1;

    for (int c = 0; c < half; ++c) {
        int bit = 1 << c;
        cur[0] = c;
        backtrack(1, n, full_mask, bit, bit << 1, bit >> 1, cur, all_solutions, true);
    }

    if (n & 1) {
        int c = half;
        int bit = 1 << c;
        cur[0] = c;
        backtrack(1, n, full_mask, bit, bit << 1, bit >> 1, cur, all_solutions, false);
    }

    return all_solutions;
}
