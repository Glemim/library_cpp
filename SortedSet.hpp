#pragma once
#include <bits/stdc++.h>

template<class T,bool Multi,class Comp=std::less<T>> class SortedSet {
private:
  static constexpr double BUCKET_RATIO=16.0;
  static constexpr unsigned int SPLIT_RATIO=24;
  int _size;
  std::vector<std::vector<T>> _data;

  std::pair<unsigned int,unsigned int> _position(const T &x) const {
    for (unsigned int i=0;i<_data.size();++i) {
      if (!Comp()(_data[i].back(),x)) {
        unsigned int j=std::upper_bound(_data[i].begin(),_data[i].end(),x,Comp())-_data[i].begin();
        if (j!=0 && !Comp()(_data[i][j-1],x)) --j;
        return {i,j};
      }
    }
    return {_data.size()-1,_data[_data.size()-1].size()};
  }
  T _pop(int i, int j) {
    T res=_data[i][j];
    _data[i].erase(_data[i].begin()+j);
    --_size;
    if (_data[i].size()==0) _data.erase(_data.begin()+i);
    return res;
  }

public:
  SortedSet() {
    _size=0;
  }
  explicit SortedSet(std::vector<T> v) {
    std::sort(v.begin(),v.end(),Comp());
    if (!Multi) v.erase(std::unique(v.begin(),v.end()),v.end());
    _size=v.size();
    int num_bucket=static_cast<int>(std::ceil(std::sqrt(static_cast<double>(_size)/BUCKET_RATIO)));
    for (int i=0;i<num_bucket;++i) {
      _data.push_back(std::vector<T>(v.begin()+_size*i/num_bucket,v.begin()+_size*(i+1)/num_bucket));
    }
  }

  bool insert(const T &x) {
    if (_size==0) {
      _data.assign(1,std::vector<T>(1,x));
      _size=1;
      return true;
    }
    auto [i,j]=_position(x);
    if (!Multi && j!=_data[i].size() && !Comp()(x,_data[i][j])) return false;
    _data[i].insert(_data[i].begin()+j,x);
    ++_size;
    if (_data[i].size()>_data.size()*SPLIT_RATIO) {
      unsigned int mid=_data[i].size()>>1;
      std::vector<T> kouhan(_data[i].begin()+mid,_data[i].end());
      _data[i].resize(mid);
      _data.insert(_data.begin()+i+1,kouhan);
    }
    return true;
  }
  bool erase(const T &x) {
    if (_size==0) return false;
    auto [i,j]=_position(x);
    if (j==_data[i].size() || Comp()(x,_data[i][j])) return false;
    _pop(i,j);
    return true;
  }
  bool contains(const T &x) const {
    if (_size==0) return false;
    auto [i,j]=_position(x);
    return j!=_data[i].size() && !Comp()(x,_data[i][j]) ;
  }
  int size() const {
    return _size;
  }
  bool empty() const {
    return _size==0;
  }
  void clear() {
    _data.clear();
    _size=0;
  }
  bool toggle(const T &x) requires (!Multi) {
    return insert(x) || !erase(x);
  }

  std::optional<T> prev(const T &x) const {
    for (int i=_data.size()-1;i>=0;--i) {
      if (Comp()(_data[i][0],x)) return *std::prev(std::lower_bound(_data[i].begin(),_data[i].end(),x,Comp()));
    }
    return std::nullopt;
  }
  std::optional<T> prev_or_same(const T &x) const {
    for (int i=_data.size()-1;i>=0;--i) {
      if (!Comp()(x,_data[i][0])) return *std::prev(std::upper_bound(_data[i].begin(),_data[i].end(),x,Comp()));
    }
    return std::nullopt;
  }
  std::optional<T> next(const T &x) const {
    for (unsigned int i=0;i<_data.size();++i) {
      if (Comp()(x,_data[i].back())) return *std::upper_bound(_data[i].begin(),_data[i].end(),x,Comp());
    }
    return std::nullopt;
  }
  std::optional<T> next_or_same(const T &x) const {
    for (unsigned int i=0;i<_data.size();++i) {
      if (!Comp()(_data[i].back(),x)) return *std::lower_bound(_data[i].begin(),_data[i].end(),x,Comp());
    }
    return std::nullopt;
  }

  T operator[](int index) const {
    if (index<0) {
      for (int i=_data.size()-1;i>=0;--i) {
        index+=_data[i].size();
        if (index>=0) return _data[i][index];
      }
    } else {
      for (unsigned int i=0;i<_data.size();++i) {
        if (index<static_cast<int>(_data[i].size())) return _data[i][index];
        index-=_data[i].size();
      }
    }
    throw std::invalid_argument("SortedSet: invalid index");
  }
  T pop(int index) {
    if (index<0) {
      for (int i=_data.size()-1;i>=0;--i) {
        index+=_data[i].size();
        if (index>=0) return _pop(i,index);
      }
    } else {
      for (unsigned int i=0;i<_data.size();++i) {
        if (index<static_cast<int>(_data[i].size())) return _pop(i,index);
        index-=_data[i].size();
      }
    }
    throw std::invalid_argument("SortedSet: invalid index");
  }
  int count_left(const T &r) const {
    int res=0;
    for (unsigned int i=0;i<_data.size();++i) {
      if (!Comp()(_data[i].back(),r)) return res+std::lower_bound(_data[i].begin(),_data[i].end(),r,Comp())-_data[i].begin();
      res+=_data[i].size();
    }
    return res;
  }
  int count_left_or_same(const T &r) const {
    int res=0;
    for (unsigned int i=0;i<_data.size();++i) {
      if (Comp()(r,_data[i].back())) return res+std::upper_bound(_data[i].begin(),_data[i].end(),r,Comp())-_data[i].begin();
      res+=_data[i].size();
    }
    return res;
  }
  int count_right(const T &l) const {
    return _size-count_left_or_same(l);
  }
  int count_right_or_same(const T &l) const {
    return _size-count_left(l);
  }
  int count_in_range(const T &l, const T &r) const {
    return count_left(r)-count_left(l);
  }
  int count_in_closed_range(const T &l, const T &r) const {
    return count_left_or_same(r)-count_left(l);
  }
  int count(const T &x) const requires (Multi) {
    return count_left_or_same(x)-count_left(x);
  }

  class iterator {
  private:
    const std::vector<std::vector<T>> *ptr;
    unsigned int i,j;
  public:
    iterator(const std::vector<std::vector<T>> *ptr, unsigned int i, unsigned int j) : ptr(ptr), i(i), j(j) {}
    bool operator==(const iterator &rhs) const = default;
    T operator*() {
      if (i==ptr->size()) throw std::out_of_range("tried to read *end()");
      return (*ptr)[i][j];
    }
    std::unique_ptr<T> operator->() {
      return std::unique_ptr<T>(new T((*ptr)[i][j]));
    }
    iterator &operator++() {
      if (i==ptr->size()) throw std::out_of_range("tried to increment end()");
      ++j;
      if (j==(*ptr)[i].size()) {
        ++i;
        j=0;
      }
      return *this;
    }
    iterator &operator--() {
      if (i==0 && j==0) throw std::out_of_range("tried to decrement begin()");
      if (j==0) {
        --i;
        j=(*ptr)[i].size();
      }
      --j;
      return *this;
    }
    iterator operator++(int) {
      if (i==ptr->size()) throw std::out_of_range("tried to increment end()");
      iterator res=*this;
      ++j;
      if (j==(*ptr)[i].size()) {
        ++i;
        j=0;
      }
      return res;
    }
    iterator operator--(int) {
      if (i==0 && j==0) throw std::out_of_range("tried to decrement begin()");
      iterator res=*this;
      if (j==0) {
        --i;
        j=(*ptr)[i].size();
      }
      --j;
      return res;
    }

  };
  iterator begin() const {
    return iterator{&_data,0,0};
  }
  iterator end() const {
    return iterator{&_data,static_cast<unsigned int>(_data.size()),0};
  }

  SortedSet operator&(const SortedSet &rhs) requires (!Multi) {
    std::vector<T> res;
    auto itl=begin();
    auto itr=rhs.begin();
    while (itl!=end() && itr!=rhs.end()) {
      if (Comp()(*itl,*itr)) {
        itl++;
      } else if (Comp()(*itr,*itl)) {
        itr++;
      } else {
        res.push_back(*itl++);
        itr++;
      }
    }
    return SortedSet(res);
  }
  SortedSet &operator&=(const SortedSet &rhs) requires (!Multi) {
    return *this=*this&rhs;
  }

  SortedSet operator|(const SortedSet &rhs) requires (!Multi) {
    std::vector<T> res;
    auto itl=begin();
    auto itr=rhs.begin();
    while (itl!=end()) res.push_back(*itl++);
    while (itr!=rhs.end()) res.push_back(*itr++);
    return SortedSet(res);
  }
  SortedSet &operator|=(const SortedSet &rhs) requires (!Multi) {
    return *this=*this|rhs;
  }

  SortedSet operator^(const SortedSet &rhs) requires (!Multi) {
    std::vector<T> res;
    auto itl=begin();
    auto itr=rhs.begin();
    while (itl!=end() || itr!=rhs.end()) {
      if (itr==rhs.end() || Comp()(*itl,*itr)) {
        res.push_back(*itl++);
      } else if (itl==end() || Comp()(*itr,*itl)) {
        res.push_back(*itr++);
      } else {
        itl++;
        itr++;
      }
    }
    return SortedSet(res);
  }
  SortedSet &operator^=(const SortedSet &rhs) requires (!Multi) {
    return *this=*this^rhs;
  }

  friend std::ostream &operator<<(std::ostream &os, const SortedSet &v) {
    if (v.empty()) return os;
    auto it=v.begin();
    os<<*it++;
    while (it!=v.end()) os<<' '<<*it++;
    return os;
  }

};