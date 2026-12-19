#pragma once
#include <bits/stdc++.h>

template<class U> class FenwickTree {
private:
  int _n;
  std::vector<U> data;
  U sum(int r) const {
    U s=U(0);
    while (r>0) {
      s+=data[r-1];
      r-=r&-r;
    }
    return s;
  }
  int max_right(U x, bool eq) const {
    if (_n==0) return 0;
    int d=1<<(31-__builtin_clz(_n));
    int i=0;
    U now=0;
    while (d) {
      int j=i+d-1;
      if (j<_n && (eq ? now+data[j]<=x : now+data[j]<x)) {
        now+=data[j];
        i+=d;
      }
      d>>=1;
    }
    return i;
  };
public:
  FenwickTree() : _n(0) {}
  FenwickTree(int n) : _n(n), data(n) {}
  FenwickTree(const std::initializer_list<U> &build) : _n(build.size()), data(build.size()) {
    auto it=build.begin();
    int i=0;
    while (it!=build.end()) add(i++,*it++);
  }
  FenwickTree(const std::vector<U> &v) : _n(v.size()), data(v.size()) {
    for (int i=0;i<_n;++i) add(i,v[i]);
  }
  void add(int p, U x) {
    assert(0<=p && p<_n);
    p++;
    while (p<=_n) {
      data[p-1]+=x;
      p+=p&-p;
    }
  }
  void set(int p, U x) {
    add(p,x-sum(p,p+1));
  }
  U sum(int l, int r) const {
    assert(0<=l && l<=r && r<=_n);
    return sum(r)-sum(l);
  }
  int max_right(int l, U x, bool eq) const {
    assert(0<=l && l<=_n);
    if (l==0) return max_right(x,eq);
    return max_right(sum(l)+x,eq);
  }
  int min_left(int r, U x, bool eq) const {
    assert(0<=r && r<=_n);
    U sum_r=sum(r);
    if (eq ? sum_r<=x : sum_r<x) return 0;
    return max_right(sum_r-x,!eq)+1;
  }
  void clear() {
    data.assign(_n,U(0));
  }
  friend std::ostream &operator<<(std::ostream &os, const FenwickTree &fen) {
    U prev=0;
    for (int i=1;i<=fen._n;++i) {
      U next=fen.sum(i);
      os<<next-prev;
      prev=next;
      if (i!=fen._n) os<<' ';
    }
    return os;
  }
};

template<class T=long long, bool ALLOW_NEGATIVE=true, bool USE_MEX=false> class FenwickMultiset {
private:
  using C=long long;
  C _all_cnt=0;
  T _all_sum=0;
  FenwickTree<C> cnt_fen;
  FenwickTree<T> sum_fen;
  FenwickTree<int> exc_fen;
  std::vector<T> cc;
  bool built=false;
  void check_cc() const {
    for (auto x : cc) assert(x>=T(0));
  }
public:
  FenwickMultiset() {}
  FenwickMultiset(const std::initializer_list<T> &init) : cc(init) { if (!ALLOW_NEGATIVE) check_cc(); }
  FenwickMultiset(const std::vector<T> &v) : cc(v) { if (!ALLOW_NEGATIVE) check_cc(); }
  void prepare(T x) {
    assert(!built);
    assert(ALLOW_NEGATIVE || x>=T(0));
    cc.push_back(x);
  }
  void prepare(const std::vector<T> &v) {
    for (auto x : v) prepare(x);
  }
  void build() {
    std::sort(cc.begin(),cc.end());
    cc.erase(std::unique(cc.begin(),cc.end()),cc.end());
    cnt_fen=FenwickTree<C>(cc.size());
    sum_fen=FenwickTree<T>(cc.size());
    if constexpr (USE_MEX) {
      exc_fen=FenwickTree<int>(cc.size());
      for (unsigned int i=0;i<cc.size();++i) exc_fen.add(i,1);
    }
    built=true;
  }
  void insert(T x, C count=1) {
    assert(built);
    unsigned int idx=std::lower_bound(cc.begin(),cc.end(),x)-cc.begin();
    assert(idx<cc.size() && cc[idx]==x);
    x*=count;
    if constexpr (USE_MEX) {
      if (cnt_fen.sum(idx,idx+1)==0) exc_fen.add(idx,-1);
    }
    cnt_fen.add(idx,count);
    sum_fen.add(idx,x);
    if constexpr (USE_MEX) {
      if (cnt_fen.sum(idx,idx+1)==0) exc_fen.add(idx,1);
    }
    _all_cnt+=count;
    _all_sum+=x;
  }
  void erase(T x, C count=1) {
    insert(x,-count);
  }
  void clear() {
    assert(built);
    cnt_fen.clear();
    sum_fen.clear();
    if constexpr (USE_MEX) {
      exc_fen.clear();
      for (unsigned int i=0;i<cc.size();++i) exc_fen.add(i,1);
    }
    _all_cnt=0;
    _all_sum=0;
  }
  T operator[](C k) const {
    assert(built);
    k%=_all_cnt;
    if (k<C(0)) k+=_all_cnt;
    return cc[cnt_fen.max_right(0,k,true)];
  }
  T kth_smallest(C k) const {
    assert(0<=k && k<_all_cnt);
    return (*this)[k];
  }
  T kth_largest(C k) const {
    assert(0<=k && k<_all_cnt);
    return (*this)[-1-k];
  }
  T pop_min(C k=0) {
    T res=kth_smallest(k);
    erase(res);
    return res;
  }
  T pop_max(C k=0) {
    T res=kth_largest(k);
    erase(res);
    return res;
  }
  std::vector<T> medians() const {
    assert(built);
    if (_all_cnt==0) return {};
    if (_all_cnt%2==1) return {(*this)[_all_cnt/2]};
    return {(*this)[_all_cnt/2-1],(*this)[_all_cnt/2]};
  }
  C size() const {
    assert(built);
    return _all_cnt;
  }
  C count_lt(T x) const {
    assert(built);
    return cnt_fen.sum(0,std::lower_bound(cc.begin(),cc.end(),x)-cc.begin());
  }
  C count_leq(T x) const {
    assert(built);
    return cnt_fen.sum(0,std::upper_bound(cc.begin(),cc.end(),x)-cc.begin());
  }
  C count_gt(T x) const {
    return _all_cnt-count_leq(x);
  }
  C count_geq(T x) const {
    return _all_cnt-count_lt(x);
  }
  C count_in_range(T l, T r) const {
    assert(l<=r);
    return count_lt(r)-count_lt(l);
  }
  T all_sum() const {
    assert(built);
    return _all_sum;
  }
  T sum_lt(T x) const {
    assert(built);
    return sum_fen.sum(0,std::lower_bound(cc.begin(),cc.end(),x)-cc.begin());
  }
  T sum_leq(T x) const {
    assert(built);
    return sum_fen.sum(0,std::upper_bound(cc.begin(),cc.end(),x)-cc.begin());
  }
  T sum_gt(T x) const {
    return _all_sum-sum_leq(x);
  }
  T sum_geq(T x) const {
    return _all_sum-sum_lt(x);
  }
  T sum_in_range(T l, T r) const {
    assert(l<=r);
    return sum_lt(r)-sum_lt(l);
  }
  T smallest_sum(C count) const {
    assert(built);
    if (_all_cnt<=count) return _all_sum;
    int k=cnt_fen.max_right(0,count,true);
    return sum_fen.sum(0,k)+cc[k]*(count-cnt_fen.sum(0,k));
  }
  T largest_sum(C count) const {
    assert(built);
    if (_all_cnt<=count) return _all_sum;
    return _all_sum-smallest_sum(_all_cnt-count);
  }
  int variety() const requires (USE_MEX) {
    assert(built);
    return (int)cc.size()-exc_fen.sum(0,cc.size());
  }
  int variety_in_range(T l, T r) const requires (USE_MEX) {
    assert(built);
    assert(l<=r);
    int p=std::lower_bound(cc.begin(),cc.end(),l)-cc.begin();
    int q=std::lower_bound(cc.begin(),cc.end(),r)-cc.begin();
    return q-p-exc_fen.sum(p,q);
  }
  T mex(T p=0) const requires (USE_MEX && std::is_integral_v<T>) {
    assert(built);
    int idx=std::lower_bound(cc.begin(),cc.end(),p)-cc.begin();
    if (idx==(int)cc.size() || cc[idx]!=p) return p;
    int r=exc_fen.max_right(idx,1,false);
    if (r==idx) return p;
    int l=idx;
    while (r-l>1) {
      int mid=(l+r)>>1;
      (cc[mid]-cc[idx]==mid-idx ? l : r)=mid;
    }
    return cc[l]+1;
  }
  std::optional<T> nearest_geq(T x) const {
    assert(built);
    unsigned int idx=std::lower_bound(cc.begin(),cc.end(),x)-cc.begin();
    unsigned int k=cnt_fen.max_right(idx,1,false);
    if (k==cc.size()) return std::nullopt;
    return cc[k];
  }
  std::optional<T> nearest_gt(T x) const {
    assert(built);
    unsigned int idx=std::upper_bound(cc.begin(),cc.end(),x)-cc.begin();
    unsigned int k=cnt_fen.max_right(idx,1,false);
    if (k==cc.size()) return std::nullopt;
    return cc[k];
  }
  std::optional<T> nearest_leq(T x) const {
    assert(built);
    unsigned int idx=std::upper_bound(cc.begin(),cc.end(),x)-cc.begin();
    unsigned int k=cnt_fen.min_left(idx,1,false);
    if (k==0) return std::nullopt;
    return cc[k-1];
  }
  std::optional<T> nearest_lt(T x) const {
    assert(built);
    unsigned int idx=std::lower_bound(cc.begin(),cc.end(),x)-cc.begin();
    unsigned int k=cnt_fen.min_left(idx,1,false);
    if (k==0) return std::nullopt;
    return cc[k-1];
  }
  std::vector<T> nearest_both(T x) const {
    assert(built);
    std::optional<T> lt=nearest_lt(x);
    std::optional<T> geq=nearest_geq(x);
    T dist=std::numeric_limits<T>::max();
    if (lt!=std::nullopt && x-lt.value()<dist) dist=x-lt.value();
    if (geq!=std::nullopt && geq.value()-x<dist) dist=geq.value()-x;
    std::vector<T> res;
    if (lt!=std::nullopt && x-lt.value()==dist) res.push_back(lt.value());
    if (geq!=std::nullopt && geq.value()-x==dist) res.push_back(geq.value());
    return res;
  }
  C max_count_leq_volume(T volume) const requires (!ALLOW_NEGATIVE) {
    assert(built);
    assert(T(0)<=volume);
    if (volume>=_all_sum) return _all_cnt;
    int k=sum_fen.max_right(0,volume,true);
    return cnt_fen.sum(0,k)+C((volume-sum_fen.sum(0,k))/cc[k]);
  };
  C min_count_geq_volume(T volume) const requires (!ALLOW_NEGATIVE) {
    assert(built);
    assert(T(0)<=volume && volume<=_all_sum);
    return _all_cnt-max_count_leq_volume(_all_sum-volume);
  }
  friend std::ostream &operator<<(std::ostream &os, const FenwickMultiset &v) {
    bool spacing=false;
    for (unsigned int i=0;i<v.cc.size();++i) {
      int c=v.cnt_fen.sum(i,i+1);
      if (c==0) continue;
      if (spacing) os<<' '; else spacing=true;
      os<<v.cc[i]<<'*'<<c;
    }
    return os;
  }
};
