#include <Rcpp.h>
#include <algorithm>
#include <cmath>
#include <string>
#include <vector>

using namespace Rcpp;

namespace {

enum class Stat { mean, sum, sd, median, min, max, percentile, frequency, data_cap };

Stat parse_statistic(const std::string& s) {
  if (s == "mean") return Stat::mean;
  if (s == "sum") return Stat::sum;
  if (s == "sd") return Stat::sd;
  if (s == "median") return Stat::median;
  if (s == "min") return Stat::min;
  if (s == "max") return Stat::max;
  if (s == "percentile") return Stat::percentile;
  if (s == "frequency" || s == "count") return Stat::frequency;
  if (s == "data.cap") return Stat::data_cap;
  stop("Unknown statistic: %s", s);
}

// Type 7 quantile (R's default) of sorted, NA-free values
double quantile7(const std::vector<double>& x, double probs) {
  const std::size_t n = x.size();
  if (probs <= 0.0) return x.front();
  if (probs >= 1.0) return x.back();
  // 1-based position, as in stats::quantile(type = 7)
  const double h = (n - 1) * probs + 1.0;
  const std::size_t hf = static_cast<std::size_t>(std::floor(h));
  if (hf >= n) return x[n - 1];
  const double frac = h - hf;
  return x[hf - 1] + frac * (x[hf] - x[hf - 1]);
}

// Statistic of the valid (non-NA) values `x` in a group of `group_size` rows.
// `x` may be reordered. Returns NA if data capture is below `threshold`.
double group_stat(std::vector<double>& x, Stat stat, double probs,
                  double threshold, int group_size) {
  const std::size_t n = x.size();
  const double capture = static_cast<double>(n) / group_size;

  if (capture < threshold) return NA_REAL;
  if (stat == Stat::frequency) return static_cast<double>(n);
  if (stat == Stat::data_cap) return capture;
  if (n == 0) return NA_REAL;

  switch (stat) {
  case Stat::mean:
  case Stat::sum: {
    double s = 0.0;
    for (double v : x) s += v;
    return stat == Stat::mean ? s / n : s;
  }
  case Stat::sd: {
    if (n < 2) return NA_REAL;
    double s = 0.0;
    for (double v : x) s += v;
    const double mean = s / n;
    double ss = 0.0;
    for (double v : x) ss += (v - mean) * (v - mean);
    return std::sqrt(ss / (n - 1.0));
  }
  case Stat::min:
    return *std::min_element(x.begin(), x.end());
  case Stat::max:
    return *std::max_element(x.begin(), x.end());
  case Stat::median:
    std::sort(x.begin(), x.end());
    return n % 2 == 1 ? x[n / 2] : (x[n / 2 - 1] + x[n / 2]) / 2.0;
  case Stat::percentile:
    std::sort(x.begin(), x.end());
    return quantile7(x, probs);
  default:
    return NA_REAL;
  }
}

} // namespace

//' Aggregate numeric columns by integer group
//'
//' @param cols List of numeric (double or integer) vectors of equal length.
//' @param group Integer group id (1..n_groups) for each row; NA rows are
//'   ignored.
//' @param n_groups Number of groups.
//' @param statistic One of "mean", "sum", "sd", "median", "min", "max",
//'   "percentile", "frequency", "data.cap".
//' @param threshold Minimum proportion (0-1) of non-NA rows in a group for a
//'   statistic to be returned; otherwise NA.
//' @param probs Probability (0-1) used when `statistic = "percentile"`.
//' @return A list of numeric vectors of length `n_groups`, named as `cols`.
//' @noRd
// [[Rcpp::export]]
List groupAggregate(List cols, IntegerVector group, int n_groups,
                    std::string statistic = "mean", double threshold = 0.0,
                    double probs = 0.5) {
  if (threshold < 0.0 || threshold > 1.0) {
    stop("threshold must be between 0 and 1.");
  }
  const Stat stat = parse_statistic(statistic);
  const R_xlen_t n = group.size();

  // Counting sort of row indices by group (stable, so rows keep their order
  // within each group and sums are accumulated in the same order as before)
  std::vector<int> group_size(n_groups, 0);
  for (R_xlen_t i = 0; i < n; ++i) {
    if (group[i] != NA_INTEGER) ++group_size[group[i] - 1];
  }
  std::vector<R_xlen_t> start(n_groups + 1, 0);
  for (int g = 0; g < n_groups; ++g) start[g + 1] = start[g] + group_size[g];
  std::vector<R_xlen_t> rows(start.back());
  std::vector<R_xlen_t> next(start.begin(), start.end() - 1);
  for (R_xlen_t i = 0; i < n; ++i) {
    if (group[i] != NA_INTEGER) rows[next[group[i] - 1]++] = i;
  }

  List out(cols.size());
  std::vector<double> values;

  for (R_xlen_t c = 0; c < cols.size(); ++c) {
    SEXP col = cols[c];
    if (Rf_xlength(col) != n) stop("All columns must be the same length as `group`.");
    const bool is_int = TYPEOF(col) == INTSXP;
    if (!is_int && TYPEOF(col) != REALSXP) stop("All columns must be numeric.");
    const double* dbl = is_int ? nullptr : REAL(col);
    const int* integer = is_int ? INTEGER(col) : nullptr;

    NumericVector res(n_groups);
    for (int g = 0; g < n_groups; ++g) {
      values.clear();
      for (R_xlen_t k = start[g]; k < start[g + 1]; ++k) {
        const R_xlen_t i = rows[k];
        if (is_int) {
          if (integer[i] != NA_INTEGER) values.push_back(integer[i]);
        } else if (!ISNAN(dbl[i])) {
          values.push_back(dbl[i]);
        }
      }
      res[g] = group_stat(values, stat, probs, threshold, group_size[g]);
    }
    out[c] = res;
  }

  out.attr("names") = cols.attr("names");
  return out;
}
