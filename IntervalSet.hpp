#pragma once
#include <bits/stdc++.h>

template<class T=long long, class V=long long, V DEFAULT=0> class IntervalSet {
private:
  using Map=std::map<T,std::pair<T,V>>;
  Map mp;
  using MapIt=typename Map::const_iterator;
  T _count=0;
  std::optional<MapIt> _get(T p) const {
    auto it=mp.upper_bound(p);
    if (it==mp.begin()) return std::nullopt;
    it--;
    if (it->first<=p && p<it->second.first) return it;
    return std::nullopt;
  }
public:
  struct Interval {
    T l,r;
    V val;
  };
  T count() {
    return _count;
  }
  MapIt lower_bound(T p) const {
    auto it=_get(p);
    if (it.has_value()) return it.value();
    return mp.upper_bound(p);
  }
  bool is_covered(T p) const {
    return _get(p).has_value();
  }
  bool is_covered(T l, T r) const {
    assert(l<=r);
    if (l==r) return true;
    auto it=_get(l);
    if (it==std::nullopt) return false;
    if (r<=it.value()->second.first) return true;
    return false;
  }
  bool same(T p, T q) const {
    auto itp=_get(p);
    auto itq=_get(q);
    if (!itp.has_value()) return false;
    if (!itq.has_value()) return false;
    return itp.value()==itq.value();
  }
  std::optional<Interval> operator[](T p) const {
    auto it=_get(p);
    if (!it.has_value()) return std::nullopt;
    return Interval(it.value()->first, it.value()->second.first, it.value()->second.second);
  }
  std::vector<Interval> intervals() {
    std::vector<Interval> res;
    for (auto [l,rv] : mp) res.emplace_back(l,rv.first,rv.second);
    return res;
  }
  T mex(T p=0) {
    auto it=mp.upper_bound(p);
    if (it==mp.begin()) return p;
    it--;
    if (it->first<=p && p<it->second.first) return it->second.first;
    return p;
  }
  template<class Func> void update(T l, T r, V val, Func callback) {
    auto it=mp.lower_bound(l);
    auto add_f=[&](T nl, T nr, T nval)->void {
      it=mp.emplace_hint(it,nl,std::make_pair(nr,nval));
      callback(nl,nr,nval,1);
      _count+=nr-nl;
    };
    auto del_f=[&]()->void {
      callback(it->first,it->second.first,it->second.second,-1);
      _count-=it->second.first-it->first;
      it=mp.erase(it);
    };
    while (it!=mp.end() && it->first<=r) {
      if (it->first==r) {
        if (it->second.second==val) {
          r=it->second.first;
          del_f();
        }
        break;
      }
      if (it->second.first<=r) {
        del_f();
      } else {
        if (it->second.second==val) {
          r=it->second.first;
          del_f();
        } else {
          auto node=*it;
          del_f();
          add_f(r,node.second.first,node.second.second);
        }
      }
    }
    if (it!=mp.begin()) {
      it--;
      if (it->second.first==l) {
        if (it->second.second==val) {
          l=it->first;
          del_f();
        }
      } else if (l<it->second.first) {
        if (it->second.second==val) {
          if (it->first<l) l=it->first;
          if (it->second.first>r) r=it->second.first;
          del_f();
        } else {
          if (r<it->second.first) {
            auto node=*it;
            it++;
            add_f(r,node.second.first,node.second.second);
            it--;
          }
          auto node=*it;
          del_f();
          add_f(node.first,l,node.second.second);
        }
      }
    }
    if (it!=mp.end()) it++;
    add_f(l,r,val);
  }
  void update(T l ,T r, V val) {
    update(l,r,val,[](T,T,V,int)->void {});
  }
  template<class Func> void insert(T l, T r, Func callback) {
    update(l,r,DEFAULT,callback);
  }
  void insert(T l, T r) {
    update(l,r,DEFAULT,[](T,T,V,int)->void {});
  }
  template<class Func> void erase(T l, T r, Func callback) {
    auto it=mp.lower_bound(l);
    auto add_f=[&](T nl, T nr, T nval)->void {
      it=mp.emplace_hint(it,nl,std::make_pair(nr,nval));
      callback(nl,nr,nval,1);
    };
    auto del_f=[&]()->void {
      callback(it->first,it->second.first,it->second.second,-1);
      it=mp.erase(it);
    };
    while (it!=mp.end() && it->first<=r) {
      if (it->first==r) break;
      if (it->second.first<=r) {
        del_f();
      } else {
        auto node=*it;
        del_f();
        add_f(r,node.second.first,node.second.second);
      }
    }
    if (it!=mp.begin()) {
      it--;
      if (l<it->second.first) {
        if (r<it->second.first) {
          auto node=*it;
          it++;
          add_f(r,node.second.first,node.second.second);
          it--;
        }
        auto node=*it;
        del_f();
        add_f(node.first,l,node.second.second);
      }
    }
  }
  void erase(T l ,T r) {
    erase(l,r,[](T,T,V,int)->void {});
  }
  friend std::ostream &operator<<(std::ostream &os, const IntervalSet &s) {
    for (auto [l,rval] : s.mp) {
      os<<"(["<<l<<","<<rval.first<<"):"<<rval.second<<") ";
    }
    return os;
  }
};