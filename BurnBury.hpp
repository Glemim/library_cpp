#pragma once
#include <bits/stdc++.h>
#include <atcoder/maxflow>

template<class T=long long, T INF=std::numeric_limits<T>::max()/4> class BurnBury {
private:
  int n;
  std::vector<T> cost0;
  std::vector<T> cost1;
  std::unordered_map<long long,T> cost01;

  struct SuperNode {
    T weight;
    std::vector<int> to;
  };
  std::vector<SuperNode> cost0sn;
  std::vector<SuperNode> cost1sn;
  std::vector<SuperNode> gain0sn;
  std::vector<SuperNode> gain1sn;
  bool solved=false;
  std::vector<bool> min_cut;
public:
  BurnBury(int n) : n(n), cost0(n,0), cost1(n,0) {
  }
  void set_cost_to_burn(int i, T cost) {
    assert(!solved);
    assert(0<=i && i<n);
    cost0[i]=cost;
  }
  void set_cost_to_bury(int i, T cost) {
    assert(!solved);
    assert(0<=i && i<n);
    cost1[i]=cost;
  }
  void set_cost_to_burn_i_and_bury_j(int i, int j, T cost) {
    assert(!solved);
    assert(0<=i && i<n);
    assert(0<=j && j<n);
    assert(cost>=0);
    cost01[(long long)i*n+j]=cost;
  }
  void set_cost_to_burn_some(std::vector<int> is, T cost) {
    assert(!solved);
    assert(cost>=0);
    if (cost>0) cost0sn.emplace_back(cost,is);
  }
  void set_cost_to_bury_some(std::vector<int> is, T cost) {
    assert(!solved);
    assert(cost>=0);
    if (cost>0) cost1sn.emplace_back(cost,is);
  }
  void set_gain_to_burn_all(std::vector<int> is, T gain) {
    assert(!solved);
    assert(gain>=0);
    if (gain>0) gain0sn.emplace_back(gain,is);
  }
  void set_gain_to_bury_all(std::vector<int> is, T gain) {
    assert(!solved);
    assert(gain>=0);
    if (gain>0) gain1sn.emplace_back(gain,is);
  }
  T solve() {
    atcoder::mf_graph<T> mfg;
    T total_gain=0;
    int s=n+cost0sn.size()+cost1sn.size()+gain0sn.size()+gain1sn.size();
    int t=s+1;
    mfg=atcoder::mf_graph<T>(t+1);
    for (int i=0;i<n;++i) {
      T cost_sum0=0;
      T cost_sum1=0;
      if (cost0[i]>=0) {
        cost_sum0+=cost0[i];
      } else {
        total_gain-=cost0[i];
        cost_sum1-=cost0[i];
      }
      if (cost1[i]>=0) {
        cost_sum1+=cost1[i];
      } else {
        total_gain-=cost1[i];
        cost_sum0-=cost1[i];
      }
      if (cost_sum0!=0) mfg.add_edge(i,t,cost_sum0);
      if (cost_sum1!=0) mfg.add_edge(s,i,cost_sum1);
    }
    for (auto [key,cost] : cost01) {
      if (cost==0) continue;
      int i=key/n;
      int j=key%n;
      mfg.add_edge(i,j,cost);
    }
    int k=n;
    for (auto x : cost0sn) {
      for (auto v : x.to) mfg.add_edge(v,k,INF);
      mfg.add_edge(k++,t,x.weight);
    }
    for (auto x : cost1sn) {
      for (auto v : x.to) mfg.add_edge(k,v,INF);
      mfg.add_edge(s,k++,x.weight);
    }
    for (auto x : gain0sn) {
      total_gain+=x.weight;
      for (auto v : x.to) mfg.add_edge(k,v,INF);
      mfg.add_edge(s,k++,x.weight);
    }
    for (auto x : gain1sn) {
      total_gain+=x.weight;
      for (auto v : x.to) mfg.add_edge(v,k,INF);
      mfg.add_edge(k++,t,x.weight);
    }
    T ans=mfg.flow(s,t,INF);
    if (ans<INF) ans-=total_gain;
    min_cut=mfg.min_cut(s);
    solved=true;
    return ans;
  }
  bool was_burned(int i) {
    assert(solved);
    return min_cut[i];
  }
};
