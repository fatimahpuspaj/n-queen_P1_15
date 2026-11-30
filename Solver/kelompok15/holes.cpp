
#include "nqueens.h"
#include <string>
#include <vector>

std::vector<std::vector<int>> solveHoles(
    int n,
    const std::vector<std::string>& grid
) {
    std::vector<std::vector<int>> solutions;

    if (n < 4 || n > 12 ||
        static_cast<int>(grid.size()) != n) {
        return solutions;
    }

    const unsigned int fullMask = (1u << n) - 1u;

    std::vector<unsigned int> allowed(n, 0u);

    for (int r = 0; r < n; ++r) {
        if (static_cast<int>(grid[r].size()) != n) {
            return solutions;
        }

        for (int c = 0; c < n; ++c) {
            if (grid[r][c] == '.') {
                allowed[r] |= (1u << c);
            } else if (grid[r][c] != 'H') {
                return solutions;
            }
        }
    }

    std::vector<int> board(n, -1);

    auto backtrack = [&](auto&& self,
                         unsigned int remainingRows,
                         unsigned int usedCols,
                         unsigned int usedDiagDown,
                         unsigned int usedDiagUp) -> void {

        if (remainingRows == 0u) {
            solutions.push_back(board);
            return;
        }

        int bestRow = -1;
        int bestCount = n + 1;
        unsigned int bestCandidates = 0u;

        unsigned int rows = remainingRows;

        // Pilih baris dengan kandidat legal paling sedikit (MRV).
        for (int r = 0; r < n; ++r) {
            unsigned int rowBit = 1u << r;

            if ((rows & rowBit) == 0u) {
                continue;
            }

            unsigned int possible = allowed[r] & ~usedCols & fullMask;
            unsigned int legal = 0u;
            int count = 0;

            for (int c = 0; c < n; ++c) {
                unsigned int colBit = 1u << c;

                if ((possible & colBit) == 0u) {
                    continue;
                }

                int diagDown = r - c + n - 1;
                int diagUp = r + c;

                if ((usedDiagDown & (1u << diagDown)) == 0u &&
                    (usedDiagUp & (1u << diagUp)) == 0u) {
                    legal |= colBit;
                    ++count;
                }
            }

            // Tidak ada posisi legal pada baris ini.
            if (count == 0) {
                return;
            }

            if (count < bestCount) {
                bestCount = count;
                bestRow = r;
                bestCandidates = legal;
            }
        }

        // Coba semua posisi legal pada baris terpilih.
        unsigned int nextRows =
            remainingRows & ~(1u << bestRow);

        for (int c = 0; c < n; ++c) {
            unsigned int colBit = 1u << c;

            if ((bestCandidates & colBit) == 0u) {
                continue;
            }

            int diagDown = bestRow - c + n - 1;
            int diagUp = bestRow + c;

            board[bestRow] = c;

            self(
                self,
                nextRows,
                usedCols | colBit,
                usedDiagDown | (1u << diagDown),
                usedDiagUp | (1u << diagUp)
            );

            board[bestRow] = -1;
        }
    };

    backtrack(
        backtrack,
        fullMask,
        0u,
        0u,
        0u
    );

    return solutions;
}
