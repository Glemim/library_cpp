#pragma once
#include <bits/stdc++.h>

template<class Path, class Point> class StaticTopTree {
private:
  using Graph=std::vector<std::vector<int>>;
  int n;
  Graph to;
  std::vector<int> vtoi;
  enum Type { VERTEX, COMPRESS, RAKE, ADD_EDGE, ADD_VERTEX };
  using Vertex=std::function<Path(int)>;
  using Compress=std::function<Path(Path,Path)>;
  using Rake=std::function<Point(Point,Point)>;
  using AddEdge=std::function<Point(Path)>;
  using AddVertex=std::function<Path(Point,int)>;
  Vertex vertex;
  Compress compress;
  Rake rake;
  AddEdge add_edge;
  AddVertex add_vertex;
  struct Node {
    Type type;
    int p,l,r,v;
  };
  std::vector<Node> nodes;
  int dfs(int v, int p) {
    for (int &u : to[v]) if (u==p) {
      std::swap(u,to[v].back());
      to[v].pop_back();
      break;
    }
    int best=0;
    int res=1;
    for (int &u : to[v]) {
      int r=dfs(u,v);
      res+=r;
      if (best<r) {
        std::swap(u,to[v][0]);
        best=r;
      }
    }
    return res;
  }
  int add_node(Type type, int l, int r, int v) {
    int i=nodes.size();
    nodes.emplace_back(type,-1,l,r,v);
    if (l!=-1) nodes[l].p=i;
    if (r!=-1) nodes[r].p=i;
    return i;
  }
  std::pair<int,int> merge(Type type, const std::vector<std::pair<int,int>> &cs) {
    if (cs.size()==1) return cs[0];
    int s=0;
    for (unsigned int i=0;i<cs.size();++i) s+=cs[i].second;
    for (unsigned int i=0;i<cs.size();++i) {
      if (s<cs[i].second) {
        auto [l,sl]=merge(type,std::vector<std::pair<int,int>>(cs.begin(),cs.begin()+i));
        auto [r,sr]=merge(type,std::vector<std::pair<int,int>>(cs.begin()+i,cs.end()));
        return {add_node(type,l,r,-1),sl+sr};
      }
      s-=cs[i].second*2;
    }
    assert(false);
  }
  std::pair<int,int> _compress(int v) {
    std::vector<std::pair<int,int>> cs={_add_vertex(v)};
    while (!to[v].empty()) cs.push_back(_add_vertex(v=to[v][0]));
    return merge(COMPRESS,cs);
  }
  std::pair<int,int> _rake(int v) {
    std::vector<std::pair<int,int>> cs;
    for (unsigned int i=1;i<to[v].size();++i) cs.push_back(_add_edge(to[v][i]));
    if (cs.empty()) return {-1,0};
    return merge(RAKE,cs);
  }
  std::pair<int,int> _add_edge(int v) {
    auto [i,s]=_compress(v);
    return {add_node(ADD_EDGE,i,-1,-1),s};
  }
  std::pair<int,int> _add_vertex(int v) {
    auto [i,s]=_rake(v);
    if (i==-1) return {vtoi[v]=add_node(VERTEX,-1,-1,v),s+1};
    return {vtoi[v]=add_node(ADD_VERTEX,i,-1,v),s+1};
  }
  void _update(int i) {
    if (nodes[i].type==VERTEX) paths[i]=vertex(nodes[i].v);
    if (nodes[i].type==COMPRESS) paths[i]=compress(paths[nodes[i].l],paths[nodes[i].r]);
    if (nodes[i].type==RAKE) points[i]=rake(points[nodes[i].l],points[nodes[i].r]);
    if (nodes[i].type==ADD_EDGE) points[i]=add_edge(paths[nodes[i].l]);
    if (nodes[i].type==ADD_VERTEX) paths[i]=add_vertex(points[nodes[i].l],nodes[i].v);
  }
  std::vector<Path> paths;
  std::vector<Point> points;
  bool initialized=false;
public:
  StaticTopTree(int n, Vertex vertex, Compress compress, Rake rake, AddEdge add_edge, AddVertex add_vertex) : n(n), to(n), vtoi(n), vertex(vertex), compress(compress), rake(rake), add_edge(add_edge), add_vertex(add_vertex) {}
  void connect(int u, int v) {
    assert(!initialized);
    to[u].push_back(v);
    to[v].push_back(u);
  }
  void init(int root=0) {
    dfs(root,-1);
    _compress(root);
    paths.resize(nodes.size());
    points.resize(nodes.size());
    for (unsigned int i=0;i<nodes.size();++i) _update(i);
    initialized=true;
  }
  void update(int v) {
    assert(initialized);
    int i=vtoi[v];
    while (i!=-1) {
      _update(i);
      i=nodes[i].p;
    }
  }
  Path ans() {
    return paths.back();
  }
};

/*
  使用例
  //ABC460 F
  int N;
  cin>>N;

  vector<int> col(N,1);
  constexpr int INF=1001001001;

  struct Path {
    int len,down,up,best;
  };
  struct Point {
    int dist,best;
  };
  auto vertex=[&]([[maybe_unused]]int v)->Path {
    if (col[v]) return {0,0,0,0};
    return {0,-INF,-INF,-INF};
  };
  auto compress=[&](Path p, Path c)->Path {
    Path res;
    res.len=p.len+1+c.len;
    res.down=max(p.down, p.len+1+c.down);
    res.up=max(c.up, c.len+1+p.up);
    res.best=max({p.best, c.best, p.up+1+c.down});
    return res;
  };
  auto rake=[&](Point l, Point r)->Point {
    return {max(l.dist,r.dist),max({l.best,r.best,l.dist+r.dist})};
  };
  auto add_edge=[&](Path x)->Point {
    return {x.down+1,x.best};
  };
  auto add_vertex=[&](Point y, [[maybe_unused]]int v)->Path {
    if (col[v]) return {0,max(y.dist,0),max(y.dist,0),max({y.best,y.dist,0})};
    return {0,y.dist,y.dist,y.best};
  };

  StaticTopTree<Path,Point> stt(N,vertex,compress,rake,add_edge,add_vertex);

  for (int i=0;i<N-1;++i) {
    int u,v;
    cin>>u>>v;
    u--;v--;
    stt.connect(u,v);
  }
  stt.init(0);

  int Q;
  cin>>Q;
  while (Q--) {
    int x;
    cin>>x;

    x--;
    col[x]^=1;
    stt.update(x);
    cout<<stt.ans().best<<'\n';
  }
 */
