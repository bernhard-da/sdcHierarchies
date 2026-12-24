#include <Rcpp.h>
#include <unordered_map>
#include <vector>
#include <string>
#include <deque>
#include <algorithm>
#include <set>

using namespace Rcpp;

// internal utils
std::unordered_map<std::string, std::vector<std::string>> build_adj_map(CharacterVector roots, CharacterVector leaves) {
  std::unordered_map<std::string, std::vector<std::string>> adj;
  for (int i = 0; i < roots.size(); ++i) {
    std::string r = as<std::string>(roots[i]);
    std::string l = as<std::string>(leaves[i]);
    if (r != l) adj[r].push_back(l);
  }
  return adj;
}

// exported function

// [[Rcpp::export]]
CharacterVector rcpp_all_nodes(DataFrame tree) {
  return tree["leaf"];
}

// [[Rcpp::export]]
CharacterVector rcpp_rootnode(DataFrame tree) {
  CharacterVector root = tree["root"], leaf = tree["leaf"];
  for (int i = 0; i < root.size(); ++i) {
    if (root[i] == leaf[i]) return CharacterVector::create(root[i]);
  }
  return CharacterVector::create(NA_STRING);
}

// [[Rcpp::export]]
bool rcpp_exists(DataFrame tree, CharacterVector leaf) {
  if (leaf.size() == 0) return false;
  CharacterVector nodes = tree["leaf"];
  std::string target = as<std::string>(leaf[0]);
  for (int i = 0; i < nodes.size(); ++i) {
    if (as<std::string>(nodes[i]) == target) return true;
  }
  return false;
}

// [[Rcpp::export]]
bool rcpp_is_rootnode(DataFrame tree, CharacterVector leaf) {
  if (leaf.size() == 0) return false;
  CharacterVector rn = rcpp_rootnode(tree);
  return !CharacterVector::is_na(rn[0]) && rn[0] == leaf[0];
}

// [[Rcpp::export]]
CharacterVector rcpp_children(DataFrame tree, CharacterVector leaf) {
  if (leaf.size() == 0) return CharacterVector::create();
  std::string target = as<std::string>(leaf[0]);
  CharacterVector v_root = tree["root"], v_leaf = tree["leaf"];
  std::vector<std::string> children;
  for (int i = 0; i < v_root.size(); ++i) {
    if (as<std::string>(v_root[i]) == target && v_root[i] != v_leaf[i]) {
      children.push_back(as<std::string>(v_leaf[i]));
    }
  }
  return wrap(children);
}

// [[Rcpp::export]]
List rcpp_bogus_codes(DataFrame tree) {
  if (tree.nrows() <= 1) {
    return List::create(Named("bogus_parent") = CharacterVector(), Named("bogus") = CharacterVector());
  }
  CharacterVector v_root = tree["root"], v_leaf = tree["leaf"];
  std::unordered_map<std::string, int> child_counts;
  for (int i = 0; i < v_root.size(); ++i) {
    if (v_root[i] != v_leaf[i]) child_counts[as<std::string>(v_root[i])]++;
  }
  std::string rn = as<std::string>(rcpp_rootnode(tree)[0]);
  std::vector<std::string> bogus_p, bogus_c;
  for (int i = 0; i < v_leaf.size(); ++i) {
    std::string leaf_node = as<std::string>(v_leaf[i]);
    if (leaf_node == rn) continue;
    std::string parent_node = as<std::string>(v_root[i]);
    if (parent_node == leaf_node) continue;
    if (child_counts[parent_node] == 1) {
      bogus_c.push_back(leaf_node);
      bogus_p.push_back(parent_node);
    }
  }
  return List::create(
    Named("bogus_parent") = wrap(bogus_p),
    Named("bogus") = wrap(bogus_c)
  );
}

// [[Rcpp::export]]
IntegerVector rcpp_levels(DataFrame tree) {
  IntegerVector res = tree["level"];
  res.names() = rcpp_all_nodes(tree);
  return res;
}

// [[Rcpp::export]]
int rcpp_nr_levels(DataFrame tree) {
  IntegerVector res = tree["level"];
  return max(res);
}

// [[Rcpp::export]]
LogicalVector rcpp_is_minimal_code(DataFrame tree) {
  CharacterVector codes = rcpp_all_nodes(tree);
  CharacterVector v_root = tree["root"], v_leaf = tree["leaf"];
  std::set<std::string> parent_set;
  for (int i = 0; i < v_root.size(); ++i) {
    if (v_root[i] != v_leaf[i]) {
      parent_set.insert(as<std::string>(v_root[i]));
    }
  }
  LogicalVector out(codes.size());
  for (int i = 0; i < codes.size(); ++i) {
    out[i] = parent_set.find(as<std::string>(codes[i])) == parent_set.end();
  }
  out.names() = codes;
  return out;
}

// [[Rcpp::export]]
LogicalVector rcpp_is_subtotal(DataFrame tree) {
  LogicalVector res = !rcpp_is_minimal_code(tree);
  res.names() = rcpp_all_nodes(tree);
  return res;
}

// [[Rcpp::export]]
CharacterVector rcpp_subtotals(DataFrame tree) {
  LogicalVector idx = rcpp_is_subtotal(tree);
  return rcpp_all_nodes(tree)[idx];
}

// [[Rcpp::export]]
DataFrame rcpp_prune(DataFrame tree, CharacterVector leaf) {
  if (!rcpp_exists(tree, leaf)) {
    return tree;
  }
  if (rcpp_is_rootnode(tree, leaf)) {
    stop("rootnode cannot be removed");
  }
  std::string target = as<std::string>(leaf[0]);
  CharacterVector v_root = tree["root"], v_leaf = tree["leaf"];
  auto adj = build_adj_map(v_root, v_leaf);
  std::set<std::string> to_rem; std::deque<std::string> q; q.push_back(target);
  while (!q.empty()) {
    std::string c = q.front();
    q.pop_front();
    to_rem.insert(c);
    if (adj.count(c)) {
      for (const auto& kid : adj[c]) {
        q.push_back(kid);
      }
    }
  }
  std::vector<int> keep;
  for (int i = 0; i < v_root.size(); ++i) {
    if (to_rem.find(as<std::string>(v_root[i])) == to_rem.end() && to_rem.find(as<std::string>(v_leaf[i])) == to_rem.end()) {
      keep.push_back(i);
    }
  }
  int n = keep.size();
  CharacterVector r_o(n), l_o(n);
  IntegerVector lev_o(n);
  IntegerVector v_lev = tree["level"];
  for (int i = 0; i < n; ++i) {
    r_o[i] = v_root[keep[i]];
    l_o[i] = v_leaf[keep[i]];
    lev_o[i] = v_lev[keep[i]];
  }
  DataFrame res = DataFrame::create(
    Named("root") = r_o,
    Named("leaf") = l_o,
    Named("level") = lev_o
  );
  res.attr("class") = CharacterVector::create("sdc_hierarchy", "data.table", "data.frame");
  return res;
}

// [[Rcpp::export]]
IntegerVector rcpp_get_sort_order(DataFrame tree) {
  CharacterVector v_root = tree["root"], v_leaf = tree["leaf"];
  std::string rn = as<std::string>(rcpp_rootnode(tree)[0]);

  // Map: Parent -> list of row-indices of leafs
  std::unordered_map<std::string, std::vector<int>> adj_idx;
  int root_row_idx = -1;

  // leafs are added as they appear
  for (int i = 0; i < v_root.size(); ++i) {
    std::string r = as<std::string>(v_root[i]);
    std::string l = as<std::string>(v_leaf[i]);
    if (r == l) {
      root_row_idx = i;
    } else {
      adj_idx[r].push_back(i);
    }
  }

  std::vector<int> sorted_indices;
  if (root_row_idx != -1) {
    std::vector<int> stack;
    stack.push_back(root_row_idx);

    while (!stack.empty()) {
      int curr_idx = stack.back();
      stack.pop_back();
      sorted_indices.push_back(curr_idx + 1);

      std::string curr_leaf = as<std::string>(v_leaf[curr_idx]);
      if (adj_idx.count(curr_leaf)) {
        const auto& children = adj_idx[curr_leaf];
        // a stack (LIFO) is used, therefore we need to push
        // leafs in reversed order
        for (auto it = children.rbegin(); it != children.rend(); ++it) {
          stack.push_back(*it);
        }
      }
    }
  }
  return wrap(sorted_indices);
}
