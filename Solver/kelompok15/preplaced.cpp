
#include "nqueens.h"

#include <vector>
#include <utility>
#include <cstdint>
#include <cstddef>

namespace {

void backtrackBitmask(
    int row,
    int n,
    uint64_t full,
    const std::vector<uint64_t>& allowed,
    uint64_t cols,
    uint64_t left,
    uint64_t right,
    std::vector<int>& board,
    std::vector<std::vector<int>>& solutions
) {
    if (row == n) {
        solutions.push_back(board);
        return;
    }

    uint64_t available = allowed[row] & ~(cols | left | right);

    bool fixed = board[row] != -1;

    while (available) {
        uint64_t bit = available & (~available + 1ULL);
        available &= available - 1ULL;

        int col = __builtin_ctzll(bit);

        if (!fixed) {
            board[row] = col;
        }

        backtrackBitmask(
            row + 1,
            n,
            full,
            allowed,
            cols | bit,
            ((left | bit) << 1) & full,
            (right | bit) >> 1,
            board,
            solutions
        );

        if (!fixed) {
            board[row] = -1;
        }
    }
}

void backtrackGeneral(
    int row,
    int n,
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

    if (board[row] != -1) {
        backtrackGeneral(
            row + 1, n, board,
            usedCol, diag1, diag2, solutions
        );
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

        backtrackGeneral(
            row + 1, n, board,
            usedCol, diag1, diag2, solutions
        );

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

    std::vector<int> board(n, -1);

    for (std::size_t i = 0; i < preplaced.size(); ++i) {
        int r = preplaced[i].first;
        int c = preplaced[i].second;

        if (r < 0 || r >= n || c < 0 || c >= n) {
            return solutions;
        }

        for (std::size_t j = 0; j < i; ++j) {
            int pr = preplaced[j].first;
            int pc = preplaced[j].second;

            int dr = r - pr;
            int dc = c - pc;

            if (dr == 0 || dc == 0 || dr == dc || dr == -dc) {
                return solutions;
            }
        }

        board[r] = c;
    }

    if (n <= 63) {
        uint64_t full = (1ULL << n) - 1ULL;

        std::vector<uint64_t> allowed(n, full);

        for (const auto& q : preplaced) {
            int r = q.first;
            int c = q.second;

            uint64_t colBit = 1ULL << c;

            for (int row = 0; row < n; ++row) {
                if (row == r) {
                    continue;
                }

                allowed[row] &= ~colBit;

                int distance = row > r ? row - r : r - row;

                int leftCol = c - distance;
                int rightCol = c + distance;

                if (leftCol >= 0) {
                    allowed[row] &= ~(1ULL << leftCol);
                }

                if (rightCol < n) {
                    allowed[row] &= ~(1ULL << rightCol);
                }
            }
        }

        for (const auto& q : preplaced) {
            allowed[q.first] = 1ULL << q.second;
        }

        backtrackBitmask(
            0,
            n,
            full,
            allowed,
            0,
            0,
            0,
            board,
            solutions
        );

        return solutions;
    }

    std::vector<unsigned char> usedCol(n, 0);
    std::vector<unsigned char> diag1(2 * n - 1, 0);
    std::vector<unsigned char> diag2(2 * n - 1, 0);

    for (const auto& q : preplaced) {
        int r = q.first;
        int c = q.second;

        usedCol[c] = 1;
        diag1[r - c + n - 1] = 1;
        diag2[r + c] = 1;
    }

    backtrackGeneral(
        0,
        n,
        board,
        usedCol,
        diag1,
        diag2,
        solutions
    );

    return solutions;
}
