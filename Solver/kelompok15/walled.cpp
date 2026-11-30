#include "nqueens.h"

#include <array>
#include <cstdint>
#include <vector>
#include <utility>

using namespace std;

class WalledSolver {
private:
    static constexpr int MAX_V = 144;
    static constexpr int WORDS = 3;

    using Bits = array<uint64_t, WORDS>;

    int V = 0;
    int best = 0;

    vector<pair<int, int>> cells;
    vector<vector<pair<int, int>>> answers;
    vector<int> chosen;

    Bits adj[MAX_V]{};

    static bool empty(const Bits& b) {
        return !(b[0] | b[1] | b[2]);
    }

    static void clearBit(Bits& b, int v) {
        b[v >> 6] &= ~(uint64_t(1) << (v & 63));
    }

    static void setBit(Bits& b, int v) {
        b[v >> 6] |= uint64_t(1) << (v & 63);
    }

    static int firstBit(const Bits& b) {
        for (int w = 0; w < WORDS; ++w) {
            uint64_t x = b[w];

            if (x != 0) {
                int bit = 0;

                while ((x & 1ULL) == 0) {
                    x >>= 1;
                    ++bit;
                }

                return (w << 6) + bit;
            }
        }

        return -1;
    }

    static Bits intersection(
        const Bits& a,
        const Bits& b
    ) {
        return {
            a[0] & b[0],
            a[1] & b[1],
            a[2] & b[2]
        };
    }

    static void removeNeighbors(
        Bits& available,
        const Bits& neighbors
    ) {
        available[0] &= ~neighbors[0];
        available[1] &= ~neighbors[1];
        available[2] &= ~neighbors[2];
    }

    void buildGraph(
        int n,
        const vector<string>& grid
    ) {
        cells.clear();

        int id[12][12];

        for (int r = 0; r < n; ++r) {
            for (int c = 0; c < n; ++c) {
                id[r][c] = -1;

                if (grid[r][c] == '.') {
                    id[r][c] =
                        static_cast<int>(cells.size());

                    cells.emplace_back(r, c);
                }
            }
        }

        V = static_cast<int>(cells.size());

        // Initially, all distinct vertices are compatible.
        for (int i = 0; i < V; ++i) {
            adj[i] = Bits{};

            for (int j = 0; j < V; ++j) {
                if (i != j) {
                    setBit(adj[i], j);
                }
            }
        }

        // Eight queen movement directions.
        const int DR[8] = {
            -1, -1, -1, 0, 0, 1, 1, 1
        };

        const int DC[8] = {
            -1, 0, 1, -1, 1, -1, 0, 1
        };

        // Construct the compatibility graph.
        // A ray stops immediately at the first wall.
        for (int i = 0; i < V; ++i) {
            int r = cells[i].first;
            int c = cells[i].second;

            for (int d = 0; d < 8; ++d) {
                int nr = r + DR[d];
                int nc = c + DC[d];

                while (
                    nr >= 0 && nr < n &&
                    nc >= 0 && nc < n
                ) {
                    if (grid[nr][nc] == 'W') {
                        break;
                    }

                    int j = id[nr][nc];

                    if (j >= 0) {
                        clearBit(adj[i], j);
                        clearBit(adj[j], i);
                    }

                    nr += DR[d];
                    nc += DC[d];
                }
            }
        }
    }

    // Greedy coloring for maximum-clique upper bound.
    void colorSort(
        const Bits& candidates,
        int order[MAX_V],
        int bounds[MAX_V],
        int& count
    ) const {

        Bits remaining = candidates;
        count = 0;

        int color = 0;

        while (!empty(remaining)) {
            ++color;

            Bits available = remaining;

            while (!empty(available)) {
                int v = firstBit(available);

                order[count] = v;
                bounds[count] = color;
                ++count;

                clearBit(remaining, v);
                clearBit(available, v);

                // Same-color vertices cannot be adjacent.
                removeNeighbors(available, adj[v]);
            }
        }
    }

    // Store every maximum solution.
    void saveSolution() {
        int sz = static_cast<int>(chosen.size());

        if (sz < best) {
            return;
        }

        if (sz > best) {
            best = sz;
            answers.clear();
        }

        vector<pair<int, int>> board;
        board.reserve(sz);

        for (int v : chosen) {
            board.push_back(cells[v]);
        }

        answers.push_back(std::move(board));
    }

    // Exact branch-and-bound maximum clique search.
    void expand(Bits candidates) {
        if (empty(candidates)) {
            saveSolution();
            return;
        }

        int order[MAX_V];
        int bounds[MAX_V];
        int count = 0;

        colorSort(
            candidates,
            order,
            bounds,
            count
        );

        for (int i = count - 1; i >= 0; --i) {

            // Preserve branches that can tie the optimum.
            if (
                static_cast<int>(chosen.size()) +
                bounds[i] < best
            ) {
                return;
            }

            int v = order[i];

            Bits next = intersection(
                candidates,
                adj[v]
            );

            chosen.push_back(v);

            if (empty(next)) {
                saveSolution();
            } else {
                expand(next);
            }

            chosen.pop_back();

            clearBit(candidates, v);
        }
    }

public:
    vector<vector<pair<int, int>>> solve(
        int n,
        const vector<string>& grid
    ) {
        best = 0;
        V = 0;

        answers.clear();
        chosen.clear();

        buildGraph(n, grid);

        Bits candidates{};

        for (int i = 0; i < V; ++i) {
            setBit(candidates, i);
        }

        expand(candidates);

        return std::move(answers);
    }
};

vector<vector<pair<int, int>>> solveWalled(
    int n,
    const vector<string>& grid
) {
    WalledSolver solver;
    return solver.solve(n, grid);
}
