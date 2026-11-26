#include "nqueens.h"

#include <vector>
#include <utility>

namespace {

void backtrack(
    int row,
    int n,
    const std::vector<int>& fixedCol,
    std::vector<int>& board,
    std::vector<unsigned char>& usedCol,
    std::vector<unsigned char>& diag1,
    std::vector<unsigned char>& diag2,
    std::vector<std::vector<int>>& solutions
) {
    if (row == n) {
        solutions.push_back(board);
        return;
    }

    if (fixedCol[row] != -1) {
        backtrack(row + 1, n, fixedCol, board,
                  usedCol, diag1, diag2, solutions);
        return;
    }

    int base = row + n - 1;

    for (int col = 0; col < n; ++col) {
        int d1 = base - col;
        int d2 = row + col;

        if (usedCol[col] || diag1[d1] || diag2[d2]) {
            continue;
        }

        board[row] = col;
        usedCol[col] = 1;
        diag1[d1] = 1;
        diag2[d2] = 1;

        backtrack(row + 1, n, fixedCol, board,
                  usedCol, diag1, diag2, solutions);

        board[row] = -1;
        usedCol[col] = 0;
        diag1[d1] = 0;
        diag2[d2] = 0;
    }
}

}

std::vector<std::vector<int>> solvePreplaced(
    int n,
    const std::vector<std::pair<int, int>>& preplaced
) {
    std::vector<std::vector<int>> solutions;

    if (n <= 0) {
        return solutions;
    }

    std::vector<int> fixedCol(n, -1);

    std::vector<unsigned char> usedCol(n, 0);
    std::vector<unsigned char> diag1(2 * n - 1, 0);
    std::vector<unsigned char> diag2(2 * n - 1, 0);

    for (const auto& q : preplaced) {
        int r = q.first;
        int c = q.second;

        if (r < 0 || r >= n || c < 0 || c >= n) {
            return solutions;
        }

        int d1 = r - c + n - 1;
        int d2 = r + c;

        if (fixedCol[r] != -1 ||
            usedCol[c] ||
            diag1[d1] ||
            diag2[d2]) {
            return solutions;
        }

        fixedCol[r] = c;
        usedCol[c] = 1;
        diag1[d1] = 1;
        diag2[d2] = 1;
    }

    std::vector<int> board(n, -1);

    for (int r = 0; r < n; ++r) {
        if (fixedCol[r] != -1) {
            board[r] = fixedCol[r];
        }
    }

    backtrack(
        0,
        n,
        fixedCol,
        board,
        usedCol,
        diag1,
        diag2,
        solutions
    );

    return solutions;
}