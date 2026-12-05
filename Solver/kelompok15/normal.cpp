#include <string>
#include <utility>
#include <vector>

#include "nqueens.h"

namespace {

template <bool Store>
long long search(int n, int startRow, unsigned cols0, unsigned diagL0, unsigned diagR0, unsigned firstRowMask,
                 int* cur, std::vector<std::vector<int>>& out) {
  const unsigned full = (1u << n) - 1u;

  unsigned avail[32], cols[32], diagL[32], diagR[32];
  long long found = 0;

  int row = startRow;
  cols[row] = cols0;
  diagL[row] = diagL0;
  diagR[row] = diagR0;
  avail[row] = ~(cols0 | diagL0 | diagR0) & full & firstRowMask;

  while (row >= startRow) {
    if (avail[row] == 0) {
      --row;
      continue;
    }
    const unsigned bit = avail[row] & (0u - avail[row]);
    avail[row] ^= bit;

    if (row == n - 1) {
      found += 2;
      if (Store) {
        cur[row] = __builtin_ctz(bit);
        out.emplace_back(cur, cur + n);
        out.emplace_back(n);
        std::vector<int>& mirror = out.back();
        for (int r = 0; r < n; ++r) mirror[r] = n - 1 - cur[r];
      }
      continue;
    }

    if (Store) cur[row] = __builtin_ctz(bit);
    const unsigned c = cols[row] | bit;
    const unsigned l = ((diagL[row] | bit) << 1) & full;
    const unsigned r = (diagR[row] | bit) >> 1;
    ++row;
    cols[row] = c;
    diagL[row] = l;
    diagR[row] = r;
    avail[row] = ~(c | l | r) & full;
  }
  return found;
}

template <bool Store>
long long run(int n, int* cur, std::vector<std::vector<int>>& out) {
  const int half = n / 2;
  const unsigned leftHalf = (1u << half) - 1u;

  long long found = search<Store>(n, 0, 0u, 0u, 0u, leftHalf, cur, out);

  if (n & 1) {
    const unsigned full = (1u << n) - 1u;
    const unsigned bit = 1u << half;
    cur[0] = half;
    found += search<Store>(n, 1, bit, (bit << 1) & full, bit >> 1, leftHalf, cur, out);
  }
  return found;
}

}

std::vector<std::vector<int>> solveNQueens(int n) {
  std::vector<std::vector<int>> solutions;
  if (n <= 0) return solutions;
  if (n == 1) {
    solutions.emplace_back(1, 0);
    return solutions;
  }

  int cur[32];
  const long long total = run<false>(n, cur, solutions);
  if (total == 0) return solutions;

  solutions.reserve(static_cast<size_t>(total));
  run<true>(n, cur, solutions);

  return solutions;
}