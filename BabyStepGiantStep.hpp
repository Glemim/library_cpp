#pragma once
#include <bits/stdc++.h>

struct ModAffine {
  using T=long long;
  T a,b;
  inline static T mod=998244353;
  static void set_mod(T m) { mod=m; }
  static T rem(T x) { x%=mod; if (x<0) x+=mod; return x; }
  T operator()(T x) { return rem(a*x+b); }
  ModAffine operator+(ModAffine rhs) { return {rem(a+rhs.a), rem(b+rhs.b)}; }
  ModAffine &operator+=(ModAffine rhs) { return *this=*this+rhs; }
  ModAffine operator+() { return {a, b}; }
  ModAffine operator-(ModAffine rhs) { return {rem(a-rhs.a), rem(b-rhs.b)}; }
  ModAffine &operator-=(ModAffine rhs) { return *this=*this-rhs; }
  ModAffine operator-() { return {rem(-a), rem(-b)}; }
  ModAffine operator*(ModAffine rhs) { return {rem(a*rhs.a), rem(b*rhs.a+rhs.b)}; }
  ModAffine &operator*=(ModAffine rhs) { return *this=*this*rhs; }
  ModAffine operator*(T rhs) { return {rem(a*rhs), rem(b*rhs)}; }
  ModAffine &operator*=(T rhs) { return *this=*this*rhs; }
  friend ModAffine operator*(T lhs, ModAffine rhs) { return {rem(lhs*rhs.a), rem(lhs*rhs.b)}; }
  static ModAffine composition(ModAffine f, ModAffine g) { return g*f; }
  static ModAffine id() { return {rem(T(1)),T(0)}; }
  static ModAffine from_affine(T a, T b) { return {rem(a),rem(b)}; }
  static ModAffine from_add(T b) { return {rem(T(1)),rem(b)}; }
  static ModAffine from_multiply(T a) { return {rem(a),rem(T(0))}; }
};

template<class T, class Func> long long baby_step_giant_step(Func f, T x, T y, long long max, bool start_at_zero=false) {
  assert(max>=0);
  if (start_at_zero && x==y) return 0;
  if (max==0) return -1;
  long long m=std::ceil(std::sqrt(max));
  while (m*m<max) ++m;
  Func fm=f;
  {
    Func g=f;
    for (long long k=m-1;k;k>>=1) {
      if (k&1) fm=fm*g;
      g=g*g;
    }
  }
  static std::unordered_map<T,std::vector<long long>> mp;
  mp.clear();
  {
    T now_y=y;
    for (long long j=0;j<m;++j) {
      mp[now_y].push_back(j);
      now_y=f(now_y);
    }
  }
  T prev_x=x;
  T next_x=fm(x);
  bool miss=false;
  for (long long i=1;i<=m;++i) {
    if (mp.contains(next_x)) {
      T test_x=prev_x;
      long long t=0;
      for (long long j : mp[next_x] | std::views::reverse) {
        for (;t<m-j;++t) test_x=f(test_x);
        if (test_x==y) return i*m-j;
      }
      if (miss) break;
      miss=true;
    }
    std::swap(prev_x,next_x);
    next_x=fm(prev_x);
  }
  return -1;
}

long long modlog(long long a, long long b, long long mod, bool start_at_zero) {
  assert(mod>=1);
  assert(a<mod);
  assert(b<mod);
  ModAffine::set_mod(mod);
  ModAffine f=ModAffine::from_affine(a,0);
  return baby_step_giant_step<long long>(f,1%mod,b,mod,start_at_zero);
}
