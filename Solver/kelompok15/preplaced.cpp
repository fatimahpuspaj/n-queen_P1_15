
#include "nqueens.h"
#include <vector>
#include <utility>

namespace {

inline int bitIndex(unsigned b) {
    return ((b & 0xAAAu) != 0u)
         | (((b & 0xCCCu) != 0u) << 1)
         | (((b & 0xF0u) != 0u) << 2)
         | (((b & 0xF00u) != 0u) << 3);
}

struct Solver {
    int n, k;
    int board[12];
    int rows[12], shift[12];

    unsigned allowed[12];
    unsigned sel[12];

    std::vector<std::vector<int>>* ans;

    void dfs(int i, unsigned cols, unsigned left, unsigned right) {
        unsigned avail = allowed[i] & ~(cols | left | right);
        int sh = shift[i];

        if (i == k - 2) {
            int r = rows[i];
            int lastRow = rows[i + 1];
            unsigned lastAllow = allowed[i + 1];
            bool ready = false;

            while (avail) {
                unsigned bit = avail & (0u - avail);
                avail ^= bit;

                unsigned last = lastAllow &
                    ~((cols | bit) |
                      ((left | bit) << sh) |
                      ((right | bit) >> sh));

                if (!last)
                    continue;

                if (!ready) {
                    for (int j = 0; j < i; ++j)
                        board[rows[j]] = bitIndex(sel[j]);

                    ready = true;
                }

                board[r] = bitIndex(bit);

                while (last) {
                    unsigned b = last & (0u - last);
                    last ^= b;

                    board[lastRow] = bitIndex(b);
                    ans->emplace_back(board, board + n);
                }
            }

            return;
        }

        while (avail) {
            unsigned bit = avail & (0u - avail);
            avail ^= bit;

            sel[i] = bit;

            dfs(
                i + 1,
                cols | bit,
                (left | bit) << sh,
                (right | bit) >> sh
            );
        }
    }
};

}

std::vector<std::vector<int>> solvePreplaced(
    int n,
    const std::vector<std::pair<int, int>>& preplaced
) {
    std::vector<std::vector<int>> ans;

    if (n < 1 || n > 12)
        return ans;

    Solver s{};
    s.n = n;
    s.ans = &ans;

    const unsigned full = (1u << n) - 1u;

    unsigned fr = 0;
    unsigned fc = 0;
    unsigned d1 = 0;
    unsigned d2 = 0;

    for (const auto& p : preplaced) {
        int r = p.first;
        int c = p.second;

        if (r < 0 || r >= n || c < 0 || c >= n)
            return ans;

        unsigned R = 1u << r;
        unsigned C = 1u << c;
        unsigned A = 1u << (r + c);
        unsigned B = 1u << (c - r + n - 1);

        if ((fr & R) || (fc & C) || (d1 & A) || (d2 & B))
            return ans;

        fr |= R;
        fc |= C;
        d1 |= A;
        d2 |= B;

        s.board[r] = c;
    }

    bool changed;

    do {
        changed = false;

        for (int r = 0; r < n; ++r) {
            unsigned R = 1u << r;

            if (fr & R)
                continue;

            unsigned a = full &
                ~(fc | (d1 >> r) | (d2 >> (n - 1 - r)));

            if (!a)
                return ans;

            if (!(a & (a - 1u))) {
                int c = bitIndex(a);

                fr |= R;
                fc |= a;
                d1 |= 1u << (r + c);
                d2 |= 1u << (c - r + n - 1);

                s.board[r] = c;
                changed = true;
            }
        }
    } while (changed);

    int k = 0;

    for (int r = 0; r < n; ++r) {
        if (fr & (1u << r))
            continue;

        unsigned a = full &
            ~(fc | (d1 >> r) | (d2 >> (n - 1 - r)));

        if (!a)
            return ans;

        s.rows[k] = r;
        s.allowed[k] = a;
        ++k;
    }

    s.k = k;

    if (k == 0) {
        ans.emplace_back(s.board, s.board + n);
        return ans;
    }

    if (k == 1) {
        unsigned avail = s.allowed[0];
        int r = s.rows[0];

        while (avail) {
            unsigned bit = avail & (0u - avail);
            avail ^= bit;

            s.board[r] = bitIndex(bit);
            ans.emplace_back(s.board, s.board + n);
        }

        return ans;
    }

    for (int i = 0; i < k - 1; ++i)
        s.shift[i] = s.rows[i + 1] - s.rows[i];

    s.dfs(0, 0, 0, 0);

    return ans;
}
