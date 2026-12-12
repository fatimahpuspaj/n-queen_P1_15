
#include "nqueens.h"
#include <vector>
#include <utility>

namespace {
inline int bi(unsigned x) {
    int i=0;
    while (!(x&1u)) x>>=1,++i;
    return i;
}

inline int bc(unsigned x) {
    int c=0;
    while (x) x&=x-1,++c;
    return c;
}

struct Solver {
    int n,k,board[12],rows[12],shift[12];
    unsigned allowed[12];
    std::vector<std::vector<int>>* ans;

    void ordered(int i,unsigned cols,unsigned l,unsigned r) {
        unsigned a=allowed[i]&~(cols|l|r);
        int row=rows[i],sh=shift[i];

        if (i==k-2) {
            int lr=rows[i+1];
            unsigned la=allowed[i+1];

            while (a) {
                unsigned b=a&-a;
                a&=a-1;
                unsigned last=la&~((cols|b)|((l|b)<<sh)|((r|b)>>sh));
                if (!last) continue;
                board[row]=bi(b);

                while (last) {
                    unsigned x=last&-last;
                    last&=last-1;
                    board[lr]=bi(x);
                    ans->emplace_back(board,board+n);
                }
            }
            return;
        }

        while (a) {
            unsigned b=a&-a;
            a&=a-1;
            board[row]=bi(b);
            ordered(i+1,cols|b,(l|b)<<sh,(r|b)>>sh);
        }
    }

    void general(int i,unsigned cols,unsigned d1,unsigned d2) {
        int row=rows[i];
        unsigned a=allowed[i]&~(cols|(d1>>row)|(d2>>(n-1-row)));

        if (i==k-1) {
            while (a) {
                unsigned b=a&-a;
                a&=a-1;
                board[row]=bi(b);
                ans->emplace_back(board,board+n);
            }
            return;
        }

        while (a) {
            unsigned b=a&-a;
            a&=a-1;
            int c=bi(b);
            board[row]=c;
            general(i+1,cols|b,d1|(1u<<(row+c)),
                    d2|(1u<<(c-row+n-1)));
        }
    }
};
}

std::vector<std::vector<int>> solvePreplaced(
    int n,const std::vector<std::pair<int,int>>& preplaced
) {
    std::vector<std::vector<int>> ans;
    if (n<1||n>12) return ans;

    Solver s{};
    s.n=n;
    s.ans=&ans;

    unsigned full=(1u<<n)-1u;
    unsigned fr=0,fc=0,d1=0,d2=0;

    for (const auto& p:preplaced) {
        int r=p.first,c=p.second;
        if (r<0||r>=n||c<0||c>=n) return ans;

        unsigned R=1u<<r,C=1u<<c;
        unsigned A=1u<<(r+c),B=1u<<(c-r+n-1);
        if ((fr&R)||(fc&C)||(d1&A)||(d2&B)) return ans;

        fr|=R; fc|=C; d1|=A; d2|=B;
        s.board[r]=c;
    }

    bool changed;
    do {
        changed=false;
        unsigned rem=full&~fr;

        while (rem) {
            int r=bi(rem);
            rem&=rem-1;
            unsigned a=full&~(fc|(d1>>r)|(d2>>(n-1-r)));

            if (!a) return ans;

            if (!(a&(a-1))) {
                int c=bi(a);
                fr|=1u<<r; fc|=a;
                d1|=1u<<(r+c);
                d2|=1u<<(c-r+n-1);
                s.board[r]=c;
                changed=true;
            }
        }
    } while (changed);

    int k=0,counts[12];
    unsigned rem=full&~fr;

    while (rem) {
        int r=bi(rem);
        rem&=rem-1;
        unsigned a=full&~(fc|(d1>>r)|(d2>>(n-1-r)));
        if (!a) return ans;

        int count=bc(a),j=k++;
        while (j>0&&counts[j-1]>count) {
            counts[j]=counts[j-1];
            s.rows[j]=s.rows[j-1];
            s.allowed[j]=s.allowed[j-1];
            --j;
        }
        counts[j]=count;
        s.rows[j]=r;
        s.allowed[j]=a;
    }

    s.k=k;

    if (!k) {
        ans.emplace_back(s.board,s.board+n);
        return ans;
    }

    if (k==1) {
        unsigned a=s.allowed[0];
        while (a) {
            unsigned b=a&-a;
            a&=a-1;
            s.board[s.rows[0]]=bi(b);
            ans.emplace_back(s.board,s.board+n);
        }
        return ans;
    }

    bool ordered=true;
    for (int i=0;i<k-1;++i) {
        if (s.rows[i]>=s.rows[i+1]) {
            ordered=false;
            break;
        }
    }

    if (ordered) {
        for (int i=0;i<k-1;++i)
            s.shift[i]=s.rows[i+1]-s.rows[i];
        s.ordered(0,0,0,0);
    } else {
        s.general(0,0,0,0);
    }

    return ans;
}
