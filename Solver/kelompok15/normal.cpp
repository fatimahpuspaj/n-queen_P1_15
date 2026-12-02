#include <vector>
#include "nqueens.h"

using namespace std;

namespace {
    void backtrack(int row, int n, int cols, int diag1, int diag2,
                   vector<int>& current_sol, vector<vector<int>>& all_solutions) {
        if (row == n) {
            all_solutions.push_back(current_sol);
            return;
        }

        int avail = ((1 << n) - 1) & ~(cols | diag1 | diag2);

        while (avail > 0) {
            int bit = avail & -avail;
            avail -= bit;

            int col = __builtin_ctz(bit);
            current_sol[row] = col;

            backtrack(
                row + 1,
                n,
                cols | bit,
                (diag1 | bit) << 1,
                (diag2 | bit) >> 1,
                current_sol,
                all_solutions
            );
        }
    }
}

vector<vector<int>> solveNQueens(int n) {
    vector<int> current_sol(n, 0);
    vector<vector<int>> all_solutions;

    if (n == 8) all_solutions.reserve(92);
    else if (n == 10) all_solutions.reserve(724);
    else if (n == 11) all_solutions.reserve(2680);
    else if (n == 12) all_solutions.reserve(14200);

    backtrack(0, n, 0, 0, 0, current_sol, all_solutions);
    return all_solutions;
}