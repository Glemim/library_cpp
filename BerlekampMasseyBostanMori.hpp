#pragma once
#include <bits/stdc++.h>
#include <atcoder/all>

template<class T> requires (std::is_same_v<T,long long> || !std::is_fundamental_v<T>) class BerlekampMasseyBostanMori {
private:
  bool initialized=false;
  static constexpr unsigned long long MOD1=754974721;  // 2^24
  static constexpr unsigned long long MOD2=167772161;  // 2^25
  static constexpr unsigned long long MOD3=469762049;  // 2^26
  static constexpr unsigned long long M2M3=MOD2*MOD3;
  static constexpr unsigned long long M3M1=MOD3*MOD1;
  static constexpr unsigned long long M1M2=MOD1*MOD2;
  static constexpr unsigned long long M1M2M3=MOD1*MOD2*MOD3;
  static constexpr unsigned long long i1=atcoder::internal::inv_gcd(M2M3,MOD1).second;
  static constexpr unsigned long long i2=atcoder::internal::inv_gcd(M3M1,MOD2).second;
  static constexpr unsigned long long i3=atcoder::internal::inv_gcd(M1M2,MOD3).second;
  std::vector<T> a;
  std::vector<T> p;
  std::vector<T> q;
  BerlekampMasseyBostanMori<atcoder::static_modint<MOD1>> *sub1=nullptr;
  BerlekampMasseyBostanMori<atcoder::static_modint<MOD2>> *sub2=nullptr;
  BerlekampMasseyBostanMori<atcoder::static_modint<MOD3>> *sub3=nullptr;
  template<class U> std::vector<U> convolve(const std::vector<U> &a, const std::vector<U> &b) {
    if constexpr (atcoder::internal::is_static_modint<U>::value) {
      switch (U::mod()) {
      case MOD1:
      case MOD2:
      case MOD3:
      case 998244353:
        return atcoder::convolution(a,b);
      }
    }
    std::vector<U> res(a.size()+b.size()-1,0);
    for (unsigned int i=0;i<a.size();++i) {
      for (unsigned int j=0;j<b.size();++j) {
        res[i+j]+=a[i]*b[j];
      }
    }
    return res;
  }
  std::vector<T> berlekamp_massey(const std::vector<T> &a) {
    std::vector<T> p(1,1);
    std::vector<T> q(1,1);
    unsigned int l=0;
    unsigned int m=1;
    T b=1;
    for (unsigned int n=0;n<a.size();++n) {
      T d=a[n];
      for (unsigned int i=1;i<=l;++i) d+=q[i]*a[n-i];
      if (d==0) {
        m++;
      } else if (l*2<=n) {
        std::vector<T> temp=q;
        q.resize(n-l+2,0);
        T dpb=d/b;
        for (unsigned int i=0;i<p.size();++i) q[m+i]-=dpb*p[i];
        l=n-l+1;
        p=std::move(temp);
        b=d;
        m=1;
      } else {
        T dpb=d/b;
        for (unsigned int i=0;i<p.size();++i) q[m+i]-=dpb*p[i];
        m++;
      }
    }
    return q;
  }
  template<class U> U bostan_mori(std::vector<U> p, std::vector<U> q, unsigned long long k) {
    assert(!q.empty());
    if (p.empty()) return 0;
    while (k) {
      std::vector<U> minus_q=q;
      for (unsigned int i=1;i<q.size();i+=2) minus_q[i]=-minus_q[i];
      std::vector<U> pq=convolve(p,minus_q);
      std::vector<U> qq=convolve(q,minus_q);
      int b=k&1;
      p.resize(pq.size()/2+(pq.size()%2==1 && b==0));
      for (unsigned int i=0;i<p.size();++i) p[i]=pq[i<<1|b];
      for (unsigned int i=0;i<q.size();++i) q[i]=qq[i<<1];
      k>>=1;
    }
    return p[0]/q[0];
  }
public:
  BerlekampMasseyBostanMori() {
    if constexpr (std::is_same_v<T,long long>) {
      sub1=new BerlekampMasseyBostanMori<atcoder::static_modint<MOD1>>;
      sub2=new BerlekampMasseyBostanMori<atcoder::static_modint<MOD2>>;
      sub3=new BerlekampMasseyBostanMori<atcoder::static_modint<MOD3>>;
    }
  }
  BerlekampMasseyBostanMori(const std::initializer_list<T> &v) : BerlekampMasseyBostanMori() {
    for (auto &x : v) push(x);
  }
  BerlekampMasseyBostanMori(const std::vector<T> &v) : BerlekampMasseyBostanMori() {
    for (auto &x : v) push(x);
  }
  ~BerlekampMasseyBostanMori() {
    if constexpr (std::is_same_v<T,long long>) {
      delete sub1;
      delete sub2;
      delete sub3;
    }
  }
  void push(T x) {
    a.push_back(x);
    if constexpr (std::is_same_v<T,long long>) {
      sub1->push(x);
      sub2->push(x);
      sub3->push(x);
    }
    initialized=false;
  }
  void init() {
    if (initialized) return;
    if constexpr (std::is_same_v<T,long long>) {
      sub1->init();
      sub2->init();
      sub3->init();
    } else {
      q=berlekamp_massey(a);
      while (!q.empty() && q.back()==0) q.pop_back();
      assert(!q.empty());
      p=convolve(a,q);
      p.resize(q.size()-1,0);
      while (!p.empty() && p.back()==0) p.pop_back();
    }
    initialized=true;
  }
  T kth_term(unsigned long long k) {
    if (!initialized) init();
    if constexpr (std::is_same_v<T,long long>) {
      unsigned long long val1=sub1->kth_term(k).val();
      unsigned long long val2=sub2->kth_term(k).val();
      unsigned long long val3=sub3->kth_term(k).val();
      unsigned long long x=0;
      x+=(val1*i1)%MOD1*M2M3;
      x+=(val2*i2)%MOD2*M3M1;
      x+=(val3*i3)%MOD3*M1M2;
      long long diff=(long long)val1-atcoder::internal::safe_mod((long long)x,(long long)MOD1);
      if (diff<0) diff+=(long long)MOD1;
      static constexpr unsigned long long offset[5]={0,0,M1M2M3,M1M2M3*2,M1M2M3*3};
      x-=offset[diff%5];
      return (long long)x;
    } else {
      return bostan_mori(p,q,k);
    }
  }
  T operator[](unsigned long long k) {
    return kth_term(k);
  }
  template<class Res> Res kth_term_to(unsigned long long k) {
    if (!initialized) init();
    std::vector<Res> p2(p.size());
    std::vector<Res> q2(q.size());
    for (unsigned int i=0;i<p.size();++i) p2[i]=p[i].template convert_to<Res>();
    for (unsigned int i=0;i<q.size();++i) q2[i]=q[i].template convert_to<Res>();
    return bostan_mori<Res>(p2,q2,k);
  }
  int size() const {
    if constexpr (std::is_same_v<T,long long>) {
      return sub1->size();
    } else {
      return a.size();
    }
  }
  void dump_raw() {
    constexpr std::ostream &os=cerr;
    bool comma=false;
    os<<'{';
    for (T &x : a) {
      if (comma) os<<','; else comma=true;
      os<<x;
    }
    os<<"}\n";
  }
  friend std::ostream &operator<<(std::ostream &os, BerlekampMasseyBostanMori &v) {
    if (!v.initialized) v.init();
    if constexpr (std::is_same_v<T,long long>) {
      os<<*v.sub1<<','<<*v.sub2<<','<<*v.sub3;
    } else if constexpr (atcoder::internal::is_static_modint<T>::value)  {
      constexpr int OFFSET=T::mod()/2;
      os<<'{';
      bool spacing=false;
      for (auto &x : v.q) {
        if (spacing) os<<' '; else spacing=true;
        os<<(int)(x+OFFSET).val()-OFFSET;
      }
      os<<'}';
    } else {
      os<<'{';
      bool spacing=false;
      for (auto &x : v.q) {
        if (spacing) os<<' '; else spacing=true;
        os<<x;
      }
      os<<'}';
    }
    return os;
  }
};
