#include <Rcpp.h>
#include <algorithm>
#include <cfenv>
#include <cfloat>
#include <chrono>
#include <cmath>
#include <limits>
#include <unordered_map>
#include <vector>

namespace {
const double inf = std::numeric_limits<double>::infinity();

double up(double x) { return std::nextafter(x, inf); }
double down(double x) { return std::nextafter(x, -inf); }

// FastTwoSum: the sign of the residual identifies the outward endpoint.
double add(double a, double b, bool upper) {
  if (std::abs(a) < std::abs(b)) std::swap(a, b);
  const double s = a + b;
  if (!std::isfinite(s)) return upper ? (s < 0 ? up(s) : s) : (s > 0 ? down(s) : s);
  const double error = b - (s - a);
  if (upper && error > 0) return up(s);
  if (!upper && error < 0) return down(s);
  return s;
}

double square(double x, bool upper) {
  if (x == 0) return 0;
  return upper ? up(x*x) : std::max(0.0, down(x*x));
}

double axis_distance(double lo, double hi, double p, bool upper) {
  if (p < lo) return add(lo, -p, upper);
  if (p > hi) return add(p, -hi, upper);
  return 0;
}

bool in_disk(double dx, double dy, double radius, bool upper_distance) {
  if (dx > radius || dy > radius) return false;
  if (dx == 0 || dy == 0) return true;
  return add(square(dx, upper_distance), square(dy, upper_distance), upper_distance)
    <= square(radius, !upper_distance);
}

bool reachable(double x0, double x1, double y0, double y1,
               double p0, double p1, double q0, double q1, double r) {
  const double dx = std::max({0.0, add(x0, -p1, false), add(p0, -x1, false)});
  const double dy = std::max({0.0, add(y0, -q1, false), add(q0, -y1, false)});
  return in_disk(dx, dy, r, false);
}

bool supported_arithmetic() {
#ifdef __FAST_MATH__
  return false;
#else
  volatile double denormal = std::numeric_limits<double>::denorm_min();
  volatile double twice = denormal + denormal;
  return std::numeric_limits<double>::is_iec559 &&
    std::numeric_limits<double>::radix == 2 &&
    std::numeric_limits<double>::digits == 53 &&
    FLT_EVAL_METHOD == 0 &&
    std::fegetround() == FE_TONEAREST && denormal > 0 && twice > denormal;
#endif
}

void require_arithmetic() {
  if (!supported_arithmetic())
    Rcpp::stop("Verified bounds require IEEE binary64 with round-to-nearest and gradual underflow.");
}

int cell_at(const Rcpp::NumericVector& edge, double x) {
  return std::min(int(edge.size()) - 2,
    std::max(0, int(std::upper_bound(edge.begin(), edge.end(), x) - edge.begin()) - 1));
}

using Clock = std::chrono::steady_clock;
bool expired(Clock::time_point start, double seconds) {
  return std::chrono::duration<double>(Clock::now() - start).count() >= seconds;
}
}

// [[Rcpp::export]]
Rcpp::List hotspot_verified_domain_cpp(Rcpp::NumericVector x, Rcpp::NumericVector y,
    Rcpp::NumericVector size, Rcpp::NumericVector weight, double radius) {
  require_arithmetic();
  Rcpp::NumericVector rlo(x.size()), rhi(x.size());
  double xmin = inf, xmax = -inf, ymin = inf, ymax = -inf, total = 0;
  for (R_xlen_t i = 0; i < x.size(); ++i) {
    rlo[i] = add(radius, size[i], false);
    rhi[i] = add(radius, size[i], true);
    if (weight[i] == 0) continue;
    xmin = std::min(xmin, add(x[i], -rhi[i], false));
    xmax = std::max(xmax, add(x[i], rhi[i], true));
    ymin = std::min(ymin, add(y[i], -rhi[i], false));
    ymax = std::max(ymax, add(y[i], rhi[i], true));
    total = add(total, weight[i], true);
  }
  return Rcpp::List::create(Rcpp::Named("x") = Rcpp::NumericVector::create(xmin, xmax),
    Rcpp::Named("y") = Rcpp::NumericVector::create(ymin, ymax),
    Rcpp::Named("rlo") = rlo, Rcpp::Named("rhi") = rhi,
    Rcpp::Named("total") = total);
}

// [[Rcpp::export]]
Rcpp::List hotspot_verified_trials_cpp(Rcpp::NumericVector cx, Rcpp::NumericVector cy,
    Rcpp::NumericVector x, Rcpp::NumericVector y, Rcpp::NumericVector rlo,
    Rcpp::NumericVector weight) {
  require_arithmetic();
  Rcpp::NumericVector lower(cx.size());
  std::vector<int> best, rows;
  int index = 0;
  for (R_xlen_t j = 0; j < cx.size(); ++j) {
    if (j % 16 == 0) Rcpp::checkUserInterrupt();
    rows.clear();
    for (R_xlen_t i = 0; i < x.size(); ++i) {
      const double dx = axis_distance(cx[j], cx[j], x[i], true);
      if (dx > rlo[i]) continue;
      const double dy = axis_distance(cy[j], cy[j], y[i], true);
      if (in_disk(dx, dy, rlo[i], true)) {
        lower[j] = add(lower[j], weight[i], false);
        rows.push_back(i + 1);
      }
    }
    if (j == 0 || lower[j] > lower[index]) {
      index = j;
      best.swap(rows);
    }
  }
  return Rcpp::List::create(Rcpp::Named("lower") = lower[index],
    Rcpp::Named("index") = index + 1, Rcpp::Named("rows") = best);
}

// [[Rcpp::export]]
Rcpp::NumericVector hotspot_verified_focal_cpp(Rcpp::NumericVector ex,
    Rcpp::NumericVector ey, Rcpp::NumericVector x, Rcpp::NumericVector y,
    Rcpp::NumericVector rhi, Rcpp::NumericVector weight, Rcpp::IntegerVector group,
    double seconds) {
  require_arithmetic();
  const auto start = Clock::now();
  const int nx = ex.size() - 1, ny = ey.size() - 1, m = nx * ny;
  std::unordered_map<long long, double> base;
  Rcpp::NumericVector cap(Rcpp::max(group));
  for (R_xlen_t i = 0; i < x.size(); ++i) {
    if (i % 1024 == 0 && expired(start, seconds)) return Rcpp::NumericVector();
    if (weight[i] == 0) continue;
    const int k = group[i] - 1;
    const long long key = static_cast<long long>(k) * m + cell_at(ey, y[i]) * nx + cell_at(ex, x[i]);
    double& sum = base[key];
    sum = add(sum, weight[i], true);
    cap[k] = std::max(cap[k], rhi[i]);
  }
  Rcpp::NumericVector focal(m);
  std::size_t visits = 0;
  for (const auto& entry : base) {
    const int bx = (entry.first % m) % nx, by = (entry.first % m) / nx;
    const double r = cap[entry.first / m];
    const int x0 = std::max(0, cell_at(ex, add(ex[bx], -r, false)) - 1);
    const int x1 = std::min(nx-1, cell_at(ex, add(ex[bx+1], r, true)) + 1);
    const int y0 = std::max(0, cell_at(ey, add(ey[by], -r, false)) - 1);
    const int y1 = std::min(ny-1, cell_at(ey, add(ey[by+1], r, true)) + 1);
    for (int j = y0; j <= y1; ++j) for (int i = x0; i <= x1; ++i) {
      if (visits++ % 2048 == 0) {
        Rcpp::checkUserInterrupt();
        if (expired(start, seconds) || visits > 20000000) return Rcpp::NumericVector();
      }
      if (!reachable(ex[i], ex[i+1], ey[j], ey[j+1],
                     ex[bx], ex[bx+1], ey[by], ey[by+1], r)) continue;
      const int c = j * nx + i;
      focal[c] = add(focal[c], entry.second, true);
    }
  }
  return focal;
}

// [[Rcpp::export]]
Rcpp::NumericVector hotspot_verified_cells_cpp(Rcpp::IntegerVector cells,
    Rcpp::NumericVector ex, Rcpp::NumericVector ey, Rcpp::NumericVector x,
    Rcpp::NumericVector y, Rcpp::NumericVector rhi, Rcpp::NumericVector weight,
    double seconds) {
  require_arithmetic();
  const auto start = Clock::now();
  const int nx = ex.size() - 1;
  Rcpp::NumericVector bound(cells.size(), NA_REAL);
  for (R_xlen_t k = 0; k < cells.size(); ++k) {
    Rcpp::checkUserInterrupt();
    double sum = 0;
    const int col = (cells[k] - 1) % nx, row = (cells[k] - 1) / nx;
    for (R_xlen_t i = 0; i < x.size(); ++i) {
      if (i % 4096 == 0 && expired(start, seconds)) return bound;
      if (weight[i] && reachable(ex[col], ex[col+1], ey[row], ey[row+1],
                                 x[i], x[i], y[i], y[i], rhi[i]))
        sum = add(sum, weight[i], true);
    }
    bound[k] = sum;
  }
  return bound;
}

// [[Rcpp::export]]
double hotspot_verified_gap_cpp(double lower, double upper) {
  require_arithmetic();
  if (std::isnan(lower) || !std::isfinite(upper) || lower < 0 || upper < lower) return NA_REAL;
  if (lower == upper) return 0;
  if (lower == 0) return 1;
  return std::min(1.0, up(add(upper, -lower, true) / upper));
}

// [[Rcpp::export]]
double hotspot_verified_percent_cpp(double gap) {
  require_arithmetic();
  if (gap == 0) return 0;
  return std::min(100.0, std::ceil(up(gap * 10000)) / 100);
}
