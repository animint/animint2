#include <Rcpp.h>
using namespace Rcpp;

// Rows are sorted by group and chunk in R. sizes describes each chunk;
// counts describes how many consecutive chunks belong to each group.
template <int RTYPE>
List common_chunks(Vector<RTYPE> x, IntegerVector sizes, IntegerVector counts) {
  typedef Vector<RTYPE> Vec;
  List common(counts.size());
  LogicalVector is_common(counts.size(), true);
  int chunk = 0, row = 0;
  for (int g = 0; g < counts.size(); ++g) {
    checkUserInterrupt();
    int width = sizes[chunk], end = row;
    bool equal_sizes = true;
    for (int j = 0; j < counts[g]; ++j) {
      equal_sizes = equal_sizes && sizes[chunk + j] == width;
      end += sizes[chunk + j];
    }
    // Unequal chunks can only share a single constant (including missingness).
    Vec value(equal_sizes ? width : 1, Vec::get_na());
    if (!equal_sizes) value[0] = x[row];
    for (int i = row; i < end; ++i) {
      int k = equal_sizes ? (i - row) % width : 0;
      typename Vec::stored_type current = x[i], previous = value[k];
      bool missing = Vec::is_na(current), was_missing = Vec::is_na(previous);
      if (equal_sizes) {
        if (missing) continue;
        if (was_missing) value[k] = current;
        else if (current != previous) is_common[g] = false;
      } else if (missing != was_missing || (!missing && current != previous)) {
        is_common[g] = false;
      } else if (RTYPE == REALSXP && missing &&
                 R_IsNA((double)current) != R_IsNA((double)previous)) {
        is_common[g] = false;
      }
    }
    // Match unique(): all missing positions count as one value.
    bool constant = true;
    for (int k = 1; k < value.size(); ++k) {
      typename Vec::stored_type a = value[0], b = value[k];
      if (Vec::is_na(a) != Vec::is_na(b) ||
          (!Vec::is_na(a) && a != b)) constant = false;
    }
    if (constant) common[g] = Vec(1, value[0]);
    else common[g] = value;
    chunk += counts[g];
    row = end;
  }
  return List::create(_["common"] = common, _["is.common"] = is_common);
}

// [[Rcpp::export(rng = false)]]
List common_chunks_cpp(SEXP x, IntegerVector sizes, IntegerVector counts) {
  double rows = 0, chunks = 0;
  for (int i = 0; i < sizes.size(); ++i) {
    int size = sizes[i];
    if (size == NA_INTEGER || size <= 0) stop("invalid chunk size");
    rows += size;
  }
  for (int i = 0; i < counts.size(); ++i) {
    int count = counts[i];
    if (count == NA_INTEGER || count <= 0) stop("invalid chunk count");
    chunks += count;
  }
  if (rows != XLENGTH(x) || rows > INT_MAX || chunks != sizes.size())
    stop("chunk dimensions do not match column");
  switch (TYPEOF(x)) {
  case REALSXP: return common_chunks<REALSXP>(x, sizes, counts);
  case INTSXP: return common_chunks<INTSXP>(x, sizes, counts);
  case LGLSXP: return common_chunks<LGLSXP>(x, sizes, counts);
  default: stop("unsupported common chunk column type");
  }
}
