#pragma once
#include <bits/stdc++.h>

template<class S, S (*op)(S,S)=nullptr, S (*e)()=nullptr, class F=void *, S (*mapping)(F,S)=nullptr, F (*composition)(F,F)=nullptr, F (*id)()=nullptr, bool COMMUTATIVE=false> class ImplicitTreap {
private:
  static constexpr bool MONOID=(e!=nullptr);
  static constexpr bool LAZY=(id!=nullptr);
  static constexpr bool USE_ACCREV=(MONOID && !COMMUTATIVE);
  using Priority=unsigned int;
  using Key=int;
  struct Xorshift {
    Priority x;
    Xorshift() : x(static_cast<Priority>(std::chrono::system_clock::now().time_since_epoch().count())) {}
    Priority operator()() {
      x^=x<<13;
      x^=x>>17;
      x^=x<<5;
      return x;
    }
  } static inline rng;
  struct Node {
    int cnt=1;
    const Priority priority;
    Node *p=nullptr;
    Node *l=nullptr;
    Node *r=nullptr;
    S val;
    S acc;
    S accrev;
    F lazy;
    bool rev=false;
    Key key;
    Node(S val, Key key) : priority(rng()), val(val), acc(val), accrev(val), key(key) {
      if constexpr (LAZY) lazy=id();
    }
    ~Node() {
      delete l;
      delete r;
    }
  };
  using NP=Node *;
  std::vector<NP> key_to_pointer={nullptr};
  NP root=nullptr;
  int get_cnt(NP t) noexcept {
    return t ? t->cnt : 0;
  }
  S get_acc(NP t) {
    if constexpr (USE_ACCREV) return t ? t->rev ? t->accrev : t->acc : e();
    return t ? t->acc : e();
  }
  S get_accrev(NP t) requires (USE_ACCREV) {
    return t ? t->rev ? t->acc : t->accrev : e();
  }
  NP update(NP t) {
    if (!t) return nullptr;
    t->cnt=get_cnt(t->l)+get_cnt(t->r)+1;
    if constexpr (MONOID) {
      t->acc=op(op(get_acc(t->l),t->val),get_acc(t->r));
      if constexpr (USE_ACCREV) t->accrev=op(op(get_accrev(t->r),t->val),get_accrev(t->l));
    }
    return t;
  }
  void propagate(NP t) {
    if (!t) return;
    if (t->rev) {
      t->rev=false;
      std::swap(t->l,t->r);
      if constexpr (USE_ACCREV) std::swap(t->acc,t->accrev);
      if (t->l) t->l->rev^=1;
      if (t->r) t->r->rev^=1;
    }
    if constexpr (LAZY) {
      for (NP s : {t->l, t->r}) if (s) {
        s->lazy=composition(t->lazy,s->lazy);
        s->acc=mapping(t->lazy,s->acc);
        if constexpr (USE_ACCREV) s->accrev=mapping(t->lazy,s->accrev);
      }
      t->val=mapping(t->lazy,t->val);
      t->lazy=id();
    }
    update(t);
  }
  NP merge(NP l, NP r) {
    if (!r) return l;
    if (!l) return r;
    propagate(l);
    propagate(r);
    if (r->priority < l->priority) {
      l->r=merge(l->r,r);
      l->r->p=l;
      return update(l);
    } else {
      r->l=merge(l,r->l);
      r->l->p=r;
      return update(r);
    }
  }
  NP merge(NP l, NP m, NP r) {
    return merge(merge(l,m),r);
  }
  std::pair<NP,NP> split(NP t, int p) {
    if (!t) return {nullptr,nullptr};
    propagate(t);
    int q=get_cnt(t->l);
    if (q<p) {
      auto s=split(t->r,p-q-1);
      if (s.first) s.first->p=t;
      if (s.second) s.second->p=nullptr;
      t->r=s.first;
      s.first=update(t);
      return s;
    } else {
      auto s=split(t->l,p);
      if (s.second) s.second->p=t;
      if (s.first) s.first->p=nullptr;
      t->l=s.second;
      s.second=update(t);
      return s;
    }
  }
  std::tuple<NP,NP,NP> split(NP t, int l, int r) {
    auto [t1,t2]=split(t,l);
    auto [t3,t4]=split(t2,r-l);
    return {t1,t3,t4};
  }
  template<class G> int max_right_rec(NP t, G g, S acc_l) requires (MONOID) {
    if (!t) return 0;
    propagate(t);
    S acc_l2=op(acc_l,get_acc(t->l));
    if (!g(acc_l2)) return max_right_rec(t->l,g,acc_l);
    S acc_l3=op(acc_l2,t->val);
    if (!g(acc_l3)) return get_cnt(t->l);
    return get_cnt(t->l)+1+max_right_rec(t->r,g,acc_l3);
  }
  template<class G> int min_left_rec(NP t, G g, S acc_r) requires (MONOID) {
    if (!t) return 0;
    propagate(t);
    S acc_r2=op(get_acc(t->r),acc_r);
    if (!g(acc_r2)) return get_cnt(t->l)+1+min_left_rec(t->r,g,acc_r);
    S acc_r3=op(t->val,acc_r2);
    if (!g(acc_r3)) return get_cnt(t->l)+1;
    return min_left_rec(t->l,g,acc_r3);
  }
  void slice_rec(NP t, std::vector<S> &v, bool erase) {
    if (!t) return;
    propagate(t);
    slice_rec(t->l,v,erase);
    v.push_back(t->val);
    if (erase) key_to_pointer[t->key]=nullptr;
    slice_rec(t->r,v,erase);
  }
  void dump(NP t, std::ostream &os, bool &spacing) {
    if (!t) return;
    propagate(t);
    dump(t->l,os,spacing);
    if (spacing) os<<' '; else spacing=true;
    os<< t->val;
    dump(t->r,os,spacing);
  }
public:
  ImplicitTreap() {}
  ImplicitTreap(int n, S x=MONOID ? e() : S{}) {
    assert(n>=0);
    insert_many(0,std::vector<S>(n,x));
  }
  ImplicitTreap(const std::vector<S> &v) {
    insert_many(0,v);
  }
  ImplicitTreap(const std::initializer_list<S> &v) {
    insert_many(0,v);
  }
  ~ImplicitTreap() {
    delete root;
  }
  int size() {
    return get_cnt(root);
  }
  bool empty() {
    return !root;
  }
  Key insert(int p, S x) {
    if (p<0) p+=size()+1;
    assert(0<=p && p<=size()+1);
    auto [t1,t2]=split(root,p);
    NP item=new Node(x,(Key)key_to_pointer.size());
    key_to_pointer.push_back(item);
    root=merge(t1,item,t2);
    return item->key;
  }
  void insert_many(int p, const std::vector<S> &xs) {
    if (p<0) p+=size()+1;
    assert(0<=p && p<=size()+1);
    auto [t1,t2]=split(root,p);
    NP items=nullptr;
    for (const S &x : xs) items=merge(items,new Node(x,-1));
    root=merge(t1,items,t2);
  }
  void insert_many(int p, const std::initializer_list<S> &xs) {
    if (p<0) p+=size()+1;
    assert(0<=p && p<=size()+1);
    auto [t1,t2]=split(root,p);
    NP items=nullptr;
    for (const S &x : xs) items=merge(items,new Node(x,-1));
    root=merge(t1,items,t2);
  }
  Key push_back(S x) {
    return insert(-1,x);
  }
  template<class ...Args> Key emplace_back(Args &&...args) {
    return insert(-1,S(args...));
  }
  Key push_front(S x) {
    return insert(0,x);
  }
  template<class ...Args> Key emplace_front(Args &&...args) {
    return insert(0,S(args...));
  }
  template<class ...Args> Key emplace(int p, Args &&...args) {
    return insert(p,S(args...));
  }
  S pop(int p) {
    if (p<0) p+=size();
    assert(0<=p && p<size());
    auto [t1,t2,t3]=split(root,p,p+1);
    root=merge(t1,t3);
    S res=t2->val;
    key_to_pointer[t2->key]=nullptr;
    delete t2;
    return res;
  }
  S pop_back() {
    return pop(-1);
  }
  S pop_front() {
    return pop(0);
  }
  void set(int p, S x) {
    if (p<0) p+=size();
    assert(0<=p && p<size());
    auto [t1,t2,t3]=split(root,p,p+1);
    int key=t2->key;
    delete t2;
    NP item=new Node(x,key);
    key_to_pointer[key]=item;
    root=merge(t1,item,t3);
  }
  S get(int p) {
    if (p<0) p+=size();
    assert(0<=p && p<size());
    auto [t1,t2,t3]=split(root,p,p+1);
    S res=t2->val;
    root=merge(t1,t2,t3);
    return res;
  }
  S operator[](int p) {
    return get(p);
  }
  S prod(int l, int r) requires (MONOID) {
    assert(0<=l && l<=r && r<=size());
    auto [t1,t2,t3]=split(root,l,r);
    S res=get_acc(t2);
    root=merge(t1,t2,t3);
    return res;
  }
  S all_prod() requires (MONOID) {
    return get_acc(root);
  }
  void apply(int p, F f) requires (LAZY) {
    if (p<0) p+=size();
    assert(0<=p && p<size());
    apply(p,p+1,f);
  }
  void apply(int l, int r, F f) requires (LAZY) {
    assert(0<=l && l<=r && r<=size());
    if (l==r) return;
    auto [t1,t2,t3]=split(root,l,r);
    t2->lazy=composition(f,t2->lazy);
    t2->acc=mapping(f,t2->acc);
    if constexpr (USE_ACCREV) t2->accrev=mapping(f,t2->accrev);
    root=merge(t1,t2,t3);
  }
  template<bool (*g)(S)> int max_right(int l) requires (MONOID) {
    return max_right(l,[](S x) { return g(x); });
  }
  template<class G> int max_right(int l, G g) requires (MONOID) {
    assert(0<=l && l<=size());
    assert(g(e()));
    if (l==size()) return size();
    auto [t1,t2]=split(root,l);
    int res=l+max_right_rec(t2,g,e());
    root=merge(t1,t2);
    return res;
  }
  template <bool (*g)(S)> int min_left(int r) requires (MONOID) {
    return min_left(r,[](S x) { return g(x); });
  }
  template<class G> int min_left(int r, G g) requires (MONOID) {
    assert(0<=r && r<=size());
    assert(g(e()));
    if (r==0) return 0;
    auto [t1,t2]=split(root,r);
    int res=min_left_rec(t1,g,e());
    root=merge(t1,t2);
    return res;
  }
  void reverse(int l, int r) {
    assert(0<=l && l<=r && r<=size());
    auto [t1,t2,t3]=split(root,l,r);
    t2->rev^=1;
    root=merge(t1,t2,t3);
  }
  void reverse() {
    reverse(0,size());
  }
  void rotate(int l, int m, int r) {
    assert(0<=l && l<=m && m<=r && r<=size());
    auto [t1,t2]=split(root,m);
    auto [t3,t4]=split(t1,l);
    auto [t5,t6]=split(t2,r-m);
    root=merge(merge(t3,t5),merge(t4,t6));
  }
  void operator<<=(long long k) {
    k%=size();
    if (k<0) k+=size();
    rotate(0,k,size());
  }
  void operator>>=(long long k) {
    (*this)<<=-k;
  }
  void swap(int i, int j) {
    assert(0<=i && i<size());
    assert(0<=j && j<size());
    if (i==j) return;
    if (i>j) std::swap(i,j);
    auto [t1,t2,t3]=split(root,j,j+1);
    auto [t4,t5,t6]=split(t1,i,i+1);
    root=merge(merge(t4,t2,t6),t5,t3);
  }
  std::vector<S> slice(int l, int r, bool erase=false) {
    assert(0<=l && l<=r && r<=size());
    auto [t1,t2,t3]=split(root,l,r);
    std::vector<S> res;
    res.reserve(r-l);
    slice_rec(t2,res,erase);
    if (erase) {
      delete t2;
      root=merge(t1,t3);
    } else {
      root=merge(t1,t2,t3);
    }
    return res;
  }
  int index(Key key) {
    if (key<0 || key>=(Key)key_to_pointer.size()) return -1;
    NP t=key_to_pointer[key];
    if (!t) return -1;
    int l=get_cnt(t->l);
    int r=get_cnt(t->r);
    if (t->rev) std::swap(l,r);
    while (true) {
      NP p=t->p;
      if (!p) break;
      if (p->r==t) l+=get_cnt(p->l)+1;
      else r+=get_cnt(p->r)+1;
      if (p->rev) std::swap(l,r);
      t=p;
    }
    return l;
  }
  friend std::ostream &operator<<(std::ostream &os, ImplicitTreap &v) {
    bool spacing=false;
    v.dump(v.root,os,spacing);
    return os;
  }
};

namespace ImplicitTreapPreset {
  template<class S, S (*op)(S,S)=nullptr, S (*e)()=nullptr, class F=void *, S (*mapping)(F,S)=nullptr, F (*composition)(F,F)=nullptr, F (*id)()=nullptr> using CommutativeImplicitTreap=ImplicitTreap<S,op,e,F,mapping,composition,id,true>;
  template<class T> constexpr T sum(T a, T b) { return a+b; }
  template<class T> constexpr T min(T a, T b) { return std::min<T>(a,b); }
  template<class T> constexpr T max(T a, T b) { return std::max<T>(a,b); }
  template<class T> constexpr T zero() { return 0; }
  template<class T> constexpr T pos_inf() { return std::numeric_limits<T>::max()/2; }
  template<class T> constexpr T neg_inf() { return std::numeric_limits<T>::lowest()/2; }
  template<class T> using SumImplicitTreap=CommutativeImplicitTreap<T,sum<T>,zero<T>>;
  template<class T> using MinImplicitTreap=CommutativeImplicitTreap<T,min<T>,pos_inf<T>>;
  template<class T> using MaxImplicitTreap=CommutativeImplicitTreap<T,max<T>,neg_inf<T>>;
  template<class T> using MinAddImplicitTreap=CommutativeImplicitTreap<T,min<T>,pos_inf<T>,T,sum<T>,sum<T>,zero<T>>;
  template<class T> using MaxAddImplicitTreap=CommutativeImplicitTreap<T,max<T>,neg_inf<T>,T,sum<T>,sum<T>,zero<T>>;
  template<class T> using MinChminImplicitTreap=CommutativeImplicitTreap<T,min<T>,pos_inf<T>,T,min<T>,min<T>,pos_inf<T>>;
  template<class T> using MaxChmaxImplicitTreap=CommutativeImplicitTreap<T,max<T>,neg_inf<T>,T,max<T>,max<T>,neg_inf<T>>;
  template<class T> struct LenSum {
    int len; T sum;
    static constexpr LenSum op(LenSum x, LenSum y) { return {x.len+y.len, x.sum+y.sum}; }
    static constexpr LenSum e() { return {0,0}; }
    friend std::ostream &operator<<(std::ostream &os, const LenSum &v) { return os<<v.sum; }
  };
  template<class T> struct Affine {
    T a,b;
    static constexpr Affine composition(Affine f, Affine g) { return {f.a*g.a, f.a*g.b+f.b}; }
    static constexpr Affine id() { return {1,0}; }
  };
  template<class T> LenSum<T> sum_affine_mapping(Affine<T> f, LenSum<T> x) {
    return {x.len, x.sum*f.a+f.b*x.len};
  }
  template<class T> using SumAffineImplicitTreap=CommutativeImplicitTreap<LenSum<T>,LenSum<T>::op,LenSum<T>::e,Affine<T>,sum_affine_mapping<T>,Affine<T>::composition,Affine<T>::id>;
  template<class T> struct Sqsum {
    int size; T sum,sqsum;
    static constexpr Sqsum op(Sqsum x, Sqsum y) { return {x.size+y.size, x.sum+y.sum, x.sqsum+y.sqsum}; }
    static constexpr Sqsum e() { return {0,0,0}; }
    friend std::ostream &operator<<(std::ostream &os, const Sqsum &v) { return os<<v.sqsum; }
  };
  template<class T> Sqsum<T> sqsum_add_mapping(T f, Sqsum<T> x) {
    return {x.size, x.sum+f*x.size, x.sqsum+f*x.sum*2 +f*f*x.size};
  }
  template<class T> using SqsumAddImplicitTreap=CommutativeImplicitTreap<Sqsum<T>,Sqsum<T>::op,Sqsum<T>::e,T,sqsum_add_mapping<T>,sum<T>,zero<T>>;
}