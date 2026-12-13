#include <string>
#include <utility>
#include <vector>

#include "nqueens.h"

namespace {

struct Ctx {
  int n, last;
  unsigned mask, topBit, endBit, sideMask, lastMask;
  int bound1, bound2;
  unsigned board[32];
  int p[32];
  std::vector<std::vector<int>>* out;
};

inline void emitPerm(Ctx& s, const int* q) {
  s.out->emplace_back(q, q + s.n);
}

inline void emitMirror(Ctx& s, const int* q) {
  const int n = s.n, last = s.last;
  int* m = s.out->emplace_back(n).data();
  for (int i = 0; i < n; ++i) m[i] = last - q[i];
}

inline void rotate(const Ctx& s, const int* q, int* r) {
  for (int i = 0; i < s.n; ++i) r[q[i]] = s.last - i;
}

void emit(Ctx& s, int classSize) {
  const int n = s.n;
  int* p = s.p;
  for (int i = 0; i < n; ++i) p[i] = __builtin_ctz(s.board[i]);

  emitPerm(s, p);
  emitMirror(s, p);
  if (classSize == 2) return;

  int r1[32];
  rotate(s, p, r1);
  emitPerm(s, r1);
  emitMirror(s, r1);
  if (classSize == 4) return;

  int r2[32], r3[32];
  rotate(s, r1, r2);
  rotate(s, r2, r3);
  emitPerm(s, r2);
  emitMirror(s, r2);
  emitPerm(s, r3);
  emitMirror(s, r3);
}

void check(Ctx& s) {
  const unsigned* board = s.board;
  const int last = s.last;

  if (board[s.bound2] == 1u) {
    int own = 1;
    unsigned ptn = 2;
    for (; own <= last; ++own, ptn <<= 1) {
      unsigned bit = 1;
      for (int you = last; board[you] != ptn && board[own] >= bit; --you) bit <<= 1;
      if (board[own] > bit) return;
      if (board[own] < bit) break;
    }
    if (own > last) {
      emit(s, 2);
      return;
    }
  }

  if (board[last] == s.endBit) {
    int own = 1, you = last - 1;
    for (; own <= last; ++own, --you) {
      unsigned bit = 1;
      for (unsigned ptn = s.topBit; ptn != board[you] && board[own] >= bit; ptn >>= 1) bit <<= 1;
      if (board[own] > bit) return;
      if (board[own] < bit) break;
    }
    if (own > last) {
      emit(s, 4);
      return;
    }
  }

  if (board[s.bound1] == s.topBit) {
    int own = 1;
    unsigned ptn = s.topBit >> 1;
    for (; own <= last; ++own, ptn >>= 1) {
      unsigned bit = 1;
      for (int you = 0; board[you] != ptn && board[own] >= bit; ++you) bit <<= 1;
      if (board[own] > bit) return;
      if (board[own] < bit) break;
    }
  }

  emit(s, 8);
}

void backtrack1(Ctx& s, int y, unsigned left, unsigned down, unsigned right) {
  unsigned bitmap = s.mask & ~(left | down | right);
  if (y == s.last) {
    if (bitmap) {
      s.board[y] = bitmap;
      emit(s, 8);
    }
    return;
  }
  if (y < s.bound1) bitmap &= ~2u;
  while (bitmap) {
    const unsigned bit = bitmap & (0u - bitmap);
    bitmap ^= bit;
    s.board[y] = bit;
    backtrack1(s, y + 1, (left | bit) << 1, down | bit, (right | bit) >> 1);
  }
}

void backtrack2(Ctx& s, int y, unsigned left, unsigned down, unsigned right) {
  unsigned bitmap = s.mask & ~(left | down | right);
  if (y == s.last) {
    if (bitmap && !(bitmap & s.lastMask)) {
      s.board[y] = bitmap;
      check(s);
    }
    return;
  }
  if (y < s.bound1) {
    bitmap &= ~s.sideMask;
  } else if (y == s.bound2) {
    if (!(down & s.sideMask)) return;
    if ((down & s.sideMask) != s.sideMask) bitmap &= s.sideMask;
  }
  while (bitmap) {
    const unsigned bit = bitmap & (0u - bitmap);
    bitmap ^= bit;
    s.board[y] = bit;
    backtrack2(s, y + 1, (left | bit) << 1, down | bit, (right | bit) >> 1);
  }
}

}

std::vector<std::vector<int>> solveNQueens(int n) {
  std::vector<std::vector<int>> solutions;
  if (n <= 0) return solutions;
  if (n == 1) {
    solutions.emplace_back(1, 0);
    return solutions;
  }
  if (n < 4) return solutions;

  solutions.reserve(static_cast<size_t>(1) << (n + 2));

  Ctx s;
  s.n = n;
  s.last = n - 1;
  s.out = &solutions;
  s.topBit = 1u << s.last;
  s.mask = (1u << n) - 1u;

  s.board[0] = 1;
  for (s.bound1 = 2; s.bound1 < s.last; ++s.bound1) {
    const unsigned bit = 1u << s.bound1;
    s.board[1] = bit;
    backtrack1(s, 2, (2u | bit) << 1, 1u | bit, bit >> 1);
  }

  s.sideMask = s.lastMask = s.topBit | 1u;
  s.endBit = s.topBit >> 1;
  for (s.bound1 = 1, s.bound2 = n - 2; s.bound1 < s.bound2; ++s.bound1, --s.bound2) {
    const unsigned bit = 1u << s.bound1;
    s.board[0] = bit;
    backtrack2(s, 1, bit << 1, bit, bit >> 1);
    s.lastMask |= s.lastMask >> 1 | s.lastMask << 1;
    s.endBit >>= 1;
  }

  return solutions;
}
