#ifndef SDC_HIERARCHIES_TREE_INDEX_H
#define SDC_HIERARCHIES_TREE_INDEX_H

#include <Rcpp.h>
#include <memory>
#include <string>
#include <unordered_map>
#include <vector>

// Derived information about a hierarchy, computed once for the whole tree.
//
// The information functions in info-functions.cpp all need the same things: the
// parent of a node, its children, its level, which nodes are bogus (eg. because
// they are the only child of a parent) and which codes contribute to a node.
// Each of them used to derive that again from the two columns of the tree, and
// to do so for every node separately is quadratic for a whole hierarchy.
//
// `TreeIndex` collects everything in one pass over the edge table and works
// with integer ids instead of strings afterwards.

struct TreeIndex {
  int root_id = -1;  // the overall rootnode, -1 if the tree has no root-row

  std::vector<std::string> name;            // id -> name
  std::unordered_map<std::string, int> id_of;  // name -> id
  std::vector<int> parent;                  // -1 for nodes without own row
  std::vector<int> level;                   // as it stands in the tree
  std::vector<std::vector<int>> children;   // in the order of the edge table
  std::vector<char> is_bogus;               // is it the only child of its parent
  std::vector<int> top;                     // top of the bogus-chain
  std::vector<int> pre;                     // id -> number in the pre-order
  std::vector<int> pre_order;               // ids in pre-order
  std::vector<int> post_order;              // ids in post-order

  // what the two sets below need and what is therefore computed with them
  mutable std::vector<int> rank;            // id -> rank in name order
  mutable std::unique_ptr<std::vector<std::vector<int>>> contrib;  // codes
  mutable std::unique_ptr<std::vector<std::vector<int>>> leaves;   // leaves

  int nr_children(int id) const { return (int)children[id].size(); }
  bool is_leaf(int id) const { return children[id].empty(); }

  // the tree holds a row for the rootnode that has itself as parent
  bool is_rootnode(int id) const { return parent[id] == id; }

  // the codes that contribute to each node, in name order; computed on demand
  const std::vector<std::vector<int>>& contributing_sets() const;

  // all leaves below each node, in the order of a breadth-first search;
  // computed on demand
  const std::vector<std::vector<int>>& descendant_leaves() const;
};

// the index of a tree: one pass over the columns and one traversal
TreeIndex build_index(const Rcpp::DataFrame& tree);

#endif  // SDC_HIERARCHIES_TREE_INDEX_H
