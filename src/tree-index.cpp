#include "tree-index.h"

#include <algorithm>

// ids, names, parent/level and the children lists: one single pass over the
// edge table. Nodes that only appear in the `root` column (eg. within a
// hand-crafted tree) get an id as well, but no parent and level 0 - that is
// exactly what the previous per-node scans came up with.
static void tree_index_build(TreeIndex& idx, const Rcpp::DataFrame& tree) {
  Rcpp::CharacterVector v_root = tree["root"], v_leaf = tree["leaf"];
  Rcpp::IntegerVector v_level = tree["level"];
  const int n_rows = v_root.size();

  idx.id_of.reserve((size_t)n_rows * 2 + 1);
  auto get_id = [&idx](const std::string& nm) -> int {
    auto it = idx.id_of.find(nm);
    if (it != idx.id_of.end()) return it->second;
    int id = (int)idx.name.size();
    idx.id_of.emplace(nm, id);
    idx.name.push_back(nm);
    idx.parent.push_back(-1);
    idx.level.push_back(0);
    idx.children.emplace_back();
    return id;
  };

  for (int i = 0; i < n_rows; ++i) {
    std::string r = Rcpp::as<std::string>(v_root[i]);
    std::string l = Rcpp::as<std::string>(v_leaf[i]);
    int rid = get_id(r);
    int lid = get_id(l);
    if (r == l) {
      // the row of the overall rootnode: it is its own parent and carries its
      // own level, exactly as the previous per-node scans came up with
      idx.root_id = lid;
      idx.parent[lid] = lid;
      idx.level[lid] = v_level[i];
      continue;
    }
    idx.children[rid].push_back(lid);
    idx.parent[lid] = rid;
    idx.level[lid] = v_level[i];
  }
}

// bogus information, the top of every bogus-chain and the traversal orders.
static void tree_index_finalize(TreeIndex& idx) {
  const int nn = (int)idx.name.size();
  idx.is_bogus.assign((size_t)nn, 0);
  idx.top.assign((size_t)nn, 0);
  idx.pre.assign((size_t)nn, -1);

  // pre- and post-order (iterative, no stack limits); the rootnode comes
  // first, then everything that is not reachable from it
  idx.pre_order.reserve((size_t)nn);
  idx.post_order.reserve((size_t)nn);
  std::vector<char> seen((size_t)nn, 0);
  std::vector<int> stack;

  auto walk = [&idx, &seen, &stack](int start) {
    if (start < 0 || seen[(size_t)start]) return;
    stack.clear();
    stack.push_back(start);
    while (!stack.empty()) {
      int v = stack.back();
      stack.pop_back();
      if (v < 0) {  // marks the node for the post-order
        idx.post_order.push_back(-v - 1);
        continue;
      }
      size_t id = (size_t)v;
      if (seen[id]) continue;
      seen[id] = 1;
      idx.pre_order.push_back(v);
      stack.push_back(-v - 1);
      const std::vector<int>& ch = idx.children[id];
      for (auto it = ch.rbegin(); it != ch.rend(); ++it) {
        if (!seen[(size_t)*it]) stack.push_back(*it);
      }
    }
  };

  walk(idx.root_id);
  for (int id = 0; id < nn; ++id) walk(id);
  for (int i = 0; i < (int)idx.pre_order.size(); ++i) {
    idx.pre[(size_t)idx.pre_order[i]] = i;
  }

  // a parent comes before its children in the pre-order
  for (int id : idx.pre_order) {
    const int p = idx.parent[(size_t)id];
    idx.is_bogus[(size_t)id] =
      (!idx.is_rootnode(id) && p >= 0 && idx.nr_children(p) == 1) ? 1 : 0;
    idx.top[(size_t)id] = idx.is_bogus[(size_t)id] ? idx.top[(size_t)p] : id;
  }
}

// the codes that contribute to each node: the leaves of the sub-tree, where
// every bogus leaf is replaced by the top of its bogus-chain. Bottom up, the
// result for a node is the union of the results of its children.
const std::vector<std::vector<int>>& TreeIndex::contributing_sets() const {
  if (contrib) return *contrib;
  const int nids = (int)name.size();

  // the codes are reported in name order; the order of std::string is the one
  // of the std::set that was used before
  std::vector<int> ids((size_t)nids);
  for (int id = 0; id < nids; ++id) ids[(size_t)id] = id;
  std::sort(ids.begin(), ids.end(), [this](int a, int b) {
    return name[(size_t)a] < name[(size_t)b];
  });
  rank.resize((size_t)nids);
  for (int i = 0; i < nids; ++i) rank[(size_t)ids[i]] = i;

  contrib.reset(new std::vector<std::vector<int>>((size_t)nids));
  std::vector<std::vector<int>>& cs = *contrib;
  std::vector<int> mark((size_t)nids, -1);

  for (int id : post_order) {
    const std::vector<int>& ch = children[(size_t)id];
    if (ch.empty()) {
      cs[(size_t)id].push_back(top[(size_t)id]);
      continue;
    }
    size_t total = 0;
    for (int c : ch) total += cs[(size_t)c].size();
    std::vector<int>& out = cs[(size_t)id];
    out.reserve(total);
    for (int c : ch) {
      for (int x : cs[(size_t)c]) {
        if (mark[(size_t)x] != id) {
          mark[(size_t)x] = id;
          out.push_back(x);
        }
      }
    }
    std::sort(out.begin(), out.end(), [this](int a, int b) {
      return rank[(size_t)a] < rank[(size_t)b];
    });
  }
  return cs;
}

// all leaves of the sub-tree of each node. The leaves of a node come in the
// order of a breadth-first search, which is the order of increasing level and,
// within a level, the order of the pre-order. Concatenating the children bottom
// up and sorting by that key gives the very same order as the traversal that
// was done per node before.
const std::vector<std::vector<int>>& TreeIndex::descendant_leaves() const {
  if (leaves) return *leaves;
  const int nids = (int)name.size();
  leaves.reset(new std::vector<std::vector<int>>((size_t)nids));
  std::vector<std::vector<int>>& ls = *leaves;

  for (int id : post_order) {
    const std::vector<int>& ch = children[(size_t)id];
    std::vector<int>& out = ls[(size_t)id];
    if (ch.empty()) {
      out.push_back(id);
      continue;
    }
    size_t total = 0;
    for (int c : ch) total += ls[(size_t)c].size();
    out.reserve(total);
    for (int c : ch) {
      out.insert(out.end(), ls[(size_t)c].begin(), ls[(size_t)c].end());
    }
    std::sort(out.begin(), out.end(), [this](int a, int b) {
      if (level[(size_t)a] != level[(size_t)b]) return level[(size_t)a] < level[(size_t)b];
      return pre[(size_t)a] < pre[(size_t)b];
    });
  }
  return ls;
}

TreeIndex build_index(const Rcpp::DataFrame& tree) {
  TreeIndex idx;
  tree_index_build(idx, tree);
  tree_index_finalize(idx);
  return idx;
}
