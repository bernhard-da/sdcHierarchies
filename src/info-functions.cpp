#include <Rcpp.h>
#include "tree-index.h"
#include <string>
#include <vector>

using namespace Rcpp;

// Everything hier_info() and hier_grid() want to know about a tree. The tree
// itself only holds the edge table, so all of the following is derived from it
// with the help of the index in tree-index.cpp. The helpers below turn the ids
// of that index back into the R objects that the exported functions return.

namespace {

// wraps a set of ids as character vector, in the order of the ids
CharacterVector wrap_names(const TreeIndex& idx, const std::vector<int>& ids) {
  CharacterVector out(ids.size());
  for (size_t i = 0; i < ids.size(); ++i) {
    out[i] = idx.name[(size_t)ids[i]];
  }
  return out;
}

// the other children of the parent, in the order of the edge table; the
// rootnode has no siblings
std::vector<int> sibling_ids(const TreeIndex& idx, int id) {
  const int p = idx.parent[(size_t)id];
  std::vector<int> siblings;
  if (p < 0 || idx.is_rootnode(id)) return siblings;
  const std::vector<int>& kids = idx.children[(size_t)p];
  siblings.reserve(kids.size());
  for (int c : kids) {
    if (c != id) siblings.push_back(c);
  }
  return siblings;
}

// names of all nodes that contribute to `id`, in name order; a leaf is only
// contributed by itself
CharacterVector contributing_names(const TreeIndex& idx, int id) {
  if (idx.is_leaf(id)) {
    CharacterVector out(1);
    out[0] = idx.name[(size_t)id];
    return out;
  }
  return wrap_names(idx, idx.contributing_sets()[(size_t)id]);
}

// the parent, eg. the one that was looked up after following bogus-chains
std::string bogus_parent_of(const TreeIndex& idx, int id) {
  const int p = idx.parent[(size_t)id];
  if (idx.is_bogus[(size_t)id] == 0) {
    return p >= 0 ? idx.name[(size_t)p] : std::string();
  }
  return idx.name[(size_t)idx.top[(size_t)id]];
}

// the id of a node, -1 if it is not part of the tree
int lookup_node(const TreeIndex& idx, const std::string& name) {
  auto it = idx.id_of.find(name);
  return it == idx.id_of.end() ? -1 : it->second;
}

// nodes[i] as a character vector of length one, with the very same string the
// user has provided (including its encoding)
CharacterVector single_name(const CharacterVector& nodes, int i) {
  CharacterVector out(1);
  SET_STRING_ELT(out, 0, STRING_ELT(nodes, i));
  return out;
}

List emit_info(const TreeIndex& idx, int id, SEXP node_field) {
  const int p = idx.parent[(size_t)id];
  const std::string parent = p >= 0 ? idx.name[(size_t)p] : std::string();
  const std::vector<int> siblings = sibling_ids(idx, id);
  const std::vector<int>& children = idx.children[(size_t)id];

  return List::create(
    Named("name") = node_field,
    Named("is_rootnode") = idx.is_rootnode(id),
    Named("level") = idx.level[(size_t)id],
    Named("is_leaf") = children.empty(),
    Named("siblings") = wrap_names(idx, siblings),
    Named("contributing_codes") = contributing_names(idx, id),
    Named("children") = wrap_names(idx, children),
    Named("parent") = parent,
    Named("is_bogus") = idx.is_bogus[(size_t)id] != 0,
    Named("parent_bogus") = bogus_parent_of(idx, id)
  );
}

}  // namespace

// the codes that contribute to one node, in name order
// [[Rcpp::export]]
CharacterVector rcpp_contributing_leaves(DataFrame tree, CharacterVector leaf) {
  if (leaf.size() == 0) return CharacterVector::create();

  const TreeIndex idx = build_index(tree);
  int id = lookup_node(idx, as<std::string>(leaf[0]));
  if (id < 0) stop("invalid leaf detected");

  return contributing_names(idx, id);
}

// is one node a bogus code, ie. the only child of its parent?
// [[Rcpp::export]]
bool rcpp_is_bogus(DataFrame tree, CharacterVector leaf) {
  if (leaf.size() == 0) stop("no node given");

  // a node that is not part of the tree is not bogus, which is what the scans
  // of the previous implementation came up with
  const TreeIndex idx = build_index(tree);
  const int id = lookup_node(idx, as<std::string>(leaf[0]));
  return id >= 0 && idx.is_bogus[(size_t)id] != 0;
}

// information about all requested nodes within one pass over the tree; this is
// what hier_info() uses - to do it node by node, the whole tree would have to
// be derived over and over
// [[Rcpp::export]]
List rcpp_info_batch(DataFrame tree, CharacterVector nodes) {
  const int nn = nodes.size();
  List out(nn);
  if (nn == 0) {
    out.names() = CharacterVector(0);
    return out;
  }

  const TreeIndex idx = build_index(tree);
  CharacterVector out_names(nn);

  for (int i = 0; i < nn; ++i) {
    const std::string name = as<std::string>(nodes[i]);
    int id = lookup_node(idx, name);
    if (id < 0) {
      std::string e = "node " + name + " does not exist in the hierarchy";
      stop(e);
    }
    out[i] = emit_info(idx, id, single_name(nodes, i));
    SET_STRING_ELT(out_names, i, STRING_ELT(nodes, i));
  }

  out.names() = out_names;
  return out;
}

// all leaves below each node of the tree, in the order of a breadth-first
// search; the list is named by the `leaf` column and so has one entry per row
// [[Rcpp::export]]
List rcpp_get_leaves_list(DataFrame tree) {
  const TreeIndex idx = build_index(tree);
  const std::vector<std::vector<int>>& leaves = idx.descendant_leaves();

  CharacterVector v_leaf = tree["leaf"];
  const int nn = v_leaf.size();
  List out(nn);

  for (int i = 0; i < nn; ++i) {
    int id = lookup_node(idx, as<std::string>(v_leaf[i]));
    out[i] = id < 0 ? CharacterVector(0) : wrap_names(idx, leaves[(size_t)id]);
  }
  out.names() = v_leaf;
  return out;
}
