#include <Rcpp.h>
#include <progress.hpp>
#include <algorithm>
#include <cmath>
#include <cstdint>
#include <limits>
#include <unordered_map>
#include <vector>

namespace {

using Real = long double;
const Real pi = std::acos(-1.0L);
const Real eps = std::numeric_limits<double>::epsilon();

struct Object { Real x, y, r, w; };
struct Class {
  Real cap = 0, width = 0;
  std::unordered_map<std::uint64_t, std::vector<int>> bins;
};

std::uint64_t key(int x, int y) {
  return (std::uint64_t(std::uint32_t(x)) << 32) | std::uint32_t(y);
}

int bucket(Real x, Real width) {
  return int(std::max(-1e9L, std::min(1e9L, std::floor(x / width))));
}

struct Index {
  std::vector<Object> objects;
  std::vector<Class> classes;
  Real margin = 0, sum_guard = 0, origin_x = 0, origin_y = 0;

  Index(Rcpp::NumericVector x, Rcpp::NumericVector y, Rcpp::NumericVector r,
        Rcpp::NumericVector w, Rcpp::IntegerVector group) {
    if (y.size() != x.size() || r.size() != x.size() ||
        w.size() != x.size() || group.size() != x.size()) {
      Rcpp::stop("Disk index inputs must have equal lengths.");
    }
    if (x.size() == 0) return;
    origin_x = x[0];
    origin_y = y[0];
    int number = Rcpp::max(group);
    if (number < 1 || number > x.size()) Rcpp::stop("Invalid radius classes.");
    classes.resize(number);
    Real scale = 1, total = 0;
    objects.reserve(x.size());
    for (R_xlen_t i = 0; i < x.size(); ++i) {
      if (!std::isfinite(x[i]) || !std::isfinite(y[i]) ||
          !std::isfinite(w[i]) || !std::isfinite(r[i]) || r[i] <= 0 ||
          group[i] < 1) Rcpp::stop("Invalid coordinates, weights or inclusion radii.");
      Object p = { Real(x[i]) - origin_x, Real(y[i]) - origin_y, r[i], w[i] };
      scale = std::max({scale, std::abs(Real(x[i])), std::abs(Real(y[i])),
                        std::abs(p.x), std::abs(p.y), p.r});
      total += std::abs(p.w);
      objects.push_back(p);
      classes[group[i] - 1].cap = std::max(classes[group[i] - 1].cap, p.r);
    }
    margin = 32 * eps * scale;
    sum_guard = 32 * eps * (x.size() + 1) * total;
    for (Class& c : classes) c.width = std::max(c.cap, scale / 1e8L);
    for (int i = 0; i < x.size(); ++i) {
      const Object& p = objects[i];
      Class& c = classes[group[i] - 1];
      c.bins[key(bucket(p.x, c.width), bucket(p.y, c.width))].push_back(i);
    }
  }

  template<class Function>
  void visit(Real x, Real y, Real reach, Function apply) const {
    for (const Class& c : classes) {
      const Real s = reach + c.cap + 8 * margin;
      const int x0 = bucket(x - s, c.width), x1 = bucket(x + s, c.width);
      const int y0 = bucket(y - s, c.width), y1 = bucket(y + s, c.width);
      if (Real(x1 - x0 + 1) * (y1 - y0 + 1) > 2 * c.bins.size() + 16) {
        for (const auto& bin : c.bins) {
          int bx = std::int32_t(bin.first >> 32);
          int by = std::int32_t(bin.first & 0xffffffffu);
          if (bx >= x0 && bx <= x1 && by >= y0 && by <= y1)
            for (int j : bin.second) apply(j);
        }
      } else {
        for (int bx = x0; bx <= x1; ++bx)
          for (int by = y0; by <= y1; ++by) {
            const auto bin = c.bins.find(key(bx, by));
            if (bin != c.bins.end())
              for (int j : bin->second) apply(j);
          }
      }
    }
  }

  Real score(Real x, Real y, std::vector<int>* selected = nullptr) const {
    Real sum = 0;
    visit(x, y, 0, [&](int j) {
      const Object& p = objects[j];
      const Real dx = x - p.x, dy = y - p.y, r = p.r + margin;
      if (dx * dx + dy * dy <= r * r) {
        sum += p.w;
        if (selected) selected->push_back(j + 1);
      }
    });
    return sum;
  }
};

struct Candidate { Real x = 0, y = 0, value = -std::numeric_limits<Real>::infinity(); };
struct Event { Real angle; int row; int type; Real x, y; };

Real circle_angle(Real a) {
  if (a < 0) a += 2 * pi;
  if (a >= 2 * pi) a -= 2 * pi;
  return a;
}

// Coordinates of an intersection in the anchor's rotated frame. Factoring
// the height avoids subtracting two nearly equal squared lengths at tangency.
Real height(Real d, Real ri, Real rj) {
  const Real s = ri + rj, t = std::abs(ri - rj);
  return std::sqrt(std::max(0.0L, (s - d) * (s + d)) *
                   std::max(0.0L, (d - t) * (d + t))) / (2 * d);
}

Real along(Real d, Real ri, Real rj) {
  return (d * d + (ri - rj) * (ri + rj)) / (2 * d);
}

} // namespace

// [[Rcpp::export]]
SEXP disk_index_cpp(Rcpp::NumericVector x, Rcpp::NumericVector y,
                    Rcpp::NumericVector radius, Rcpp::NumericVector value,
                    Rcpp::IntegerVector group) {
  return Rcpp::XPtr<Index>(new Index(x, y, radius, value, group), true);
}

// [[Rcpp::export]]
Rcpp::NumericVector disk_scores_cpp(SEXP index, Rcpp::NumericVector x,
                                    Rcpp::NumericVector y, bool progress = false) {
  const Rcpp::XPtr<Index> idx(index);
  if (x.size() != y.size()) Rcpp::stop("Target coordinates must have equal lengths.");
  Rcpp::NumericVector out(x.size());
  Progress bar(x.size(), progress);
  for (R_xlen_t i = 0; i < x.size(); ++i) {
    if (i % 256 == 0) Rcpp::checkUserInterrupt();
    bar.increment();
    out[i] = std::isfinite(x[i]) && std::isfinite(y[i]) ?
      double(idx->score(Real(x[i]) - idx->origin_x, Real(y[i]) - idx->origin_y)) : NA_REAL;
  }
  return out;
}

// [[Rcpp::export]]
Rcpp::IntegerVector disk_members_cpp(SEXP index, double x, double y) {
  const Rcpp::XPtr<Index> idx(index);
  std::vector<int> selected;
  idx->score(Real(x) - idx->origin_x, Real(y) - idx->origin_y, &selected);
  std::sort(selected.begin(), selected.end());
  return Rcpp::wrap(selected);
}

// [[Rcpp::export]]
Rcpp::List disk_cell_bounds_cpp(SEXP index, Rcpp::NumericVector x,
                               Rcpp::NumericVector y, double half,
                               bool collect_anchors) {
  const Rcpp::XPtr<Index> idx(index);
  if (x.size() != y.size() || !std::isfinite(half) || half <= 0)
    Rcpp::stop("Invalid centre-cell coordinates or size.");
  Rcpp::NumericVector bound(x.size());
  std::vector<bool> anchor(collect_anchors ? idx->objects.size() : 0, false);
  int max_size = 0;
  for (R_xlen_t k = 0; k < x.size(); ++k) {
    if (k % 256 == 0) Rcpp::checkUserInterrupt();
    const Real cx = Real(x[k]) - idx->origin_x, cy = Real(y[k]) - idx->origin_y;
    Real sum = 0;
    int count = 0;
    idx->visit(cx, cy, half, [&](int j) {
      const Object& p = idx->objects[j];
      const Real dx = std::max(0.0L, std::abs(cx - p.x) - half);
      const Real dy = std::max(0.0L, std::abs(cy - p.y) - half);
      const Real r = p.r + 4 * idx->margin;
      if (dx * dx + dy * dy <= r * r) {
        sum += p.w;
        ++count;
        if (collect_anchors) anchor[j] = true;
      }
    });
    bound[k] = double(sum + idx->sum_guard);
    max_size = std::max(max_size, count);
  }
  std::vector<int> rows;
  for (std::size_t j = 0; j < anchor.size(); ++j)
    if (anchor[j]) rows.push_back(static_cast<int>(j) + 1);
  return Rcpp::List::create(Rcpp::Named("bounds") = bound,
                            Rcpp::Named("anchors") = rows,
                            Rcpp::Named("max_local") = max_size);
}

// [[Rcpp::export]]
Rcpp::List disk_sweep_cpp(SEXP index, Rcpp::IntegerVector anchors,
                         Rcpp::LogicalVector retained, Rcpp::NumericVector raster) {
  const Rcpp::XPtr<Index> idx(index);
  if (retained.size() && raster.size() != 5)
    Rcpp::stop("A screened sweep requires raster geometry.");
  const auto in_domain = [&](Real x, Real y) {
    if (!retained.size()) return true;
    const int nx = int(raster[3]), ny = int(raster[4]);
    const Real u = (x + idx->origin_x - raster[0]) / raster[2];
    const Real v = (raster[1] - y - idx->origin_y) / raster[2];
    if (u < 0 || v < 0 || u > nx || v > ny) return false;
    const int col = std::min(nx - 1, int(u)), row = std::min(ny - 1, int(v));
    return bool(retained[row * nx + col]);
  };
  std::vector<bool> generates(idx->objects.size(), false);
  Candidate best;
  const auto try_centre = [&](Real x, Real y) {
    // Score the representable centre that will actually be returned.
    x = Real(double(x + idx->origin_x)) - idx->origin_x;
    y = Real(double(y + idx->origin_y)) - idx->origin_y;
    if (!in_domain(x, y)) return;
    const Real value = idx->score(x, y);
    if (value > best.value) best = { x, y, value };
  };
  for (int i : anchors) {
    if (i < 1 || static_cast<std::size_t>(i) > idx->objects.size())
      Rcpp::stop("Invalid sweep anchor.");
    generates[i - 1] = true;
    const Object& p = idx->objects[i - 1];
    try_centre(p.x, p.y);
  }
  std::size_t n_events = 0, n_confirmed = 0;
  std::vector<Event> events;
  for (int a : anchors) {
    if (a % 32 == 1) Rcpp::checkUserInterrupt();
    const int i = a - 1;
    const Object& p = idx->objects[i];
    Real active = p.w;
    events.clear();
    idx->visit(p.x, p.y, p.r, [&](int j) {
      if (j == i) return;
      const Object& q = idx->objects[j];
      const Real dx = q.x - p.x, dy = q.y - p.y;
      const Real d2 = dx * dx + dy * dy;
      const Real rr = q.r + 4 * idx->margin;
      if (d2 > (p.r + rr) * (p.r + rr)) return;
      const Real d = std::sqrt(d2);
      if (d == 0) {
        if (p.r <= rr) active += q.w;
        return;
      }
      const Real phi = std::atan2(dy, dx);
      if (d + p.r <= rr) {
        active += q.w;
      } else if (d + rr >= p.r) {
        const Real alpha = std::atan2(height(d, p.r, rr), along(d, p.r, rr));
        const Real first = circle_angle(phi - alpha), last = circle_angle(phi + alpha);
        if (first > last) active += q.w;
        events.push_back({first, j, 1, 0, 0});
        events.push_back({last, j, -1, 0, 0});
      }
      if (generates[j] && j > i &&
          d <= p.r + q.r + idx->margin &&
          d >= std::abs(p.r - q.r) - idx->margin) {
        const Real t = std::max(-p.r, std::min(p.r, along(d, p.r, q.r)));
        const Real h = height(d, p.r, q.r);
        const Real alpha = std::atan2(h, t);
        for (int side : {-1, 1}) {
          events.push_back({circle_angle(phi + side * alpha), j, 0,
            p.x + (t * dx - side * h * dy) / d,
            p.y + (t * dy + side * h * dx) / d});
          if (h == 0) break;
        }
      }
    });
    n_events += events.size();
    std::sort(events.begin(), events.end(), [](const Event& a, const Event& b) {
      return a.angle < b.angle;
    });
    for (std::size_t k = 0; k < events.size();) {
      std::size_t end = k + 1;
      while (end < events.size() && events[end].angle - events[k].angle <= 128 * eps) ++end;
      for (std::size_t t = k; t < end; ++t)
        if (events[t].type == 1) active += idx->objects[events[t].row].w;
      if (active + idx->sum_guard >= best.value) {
        for (std::size_t t = k; t < end; ++t) if (events[t].type == 0) {
          ++n_confirmed;
          try_centre(events[t].x, events[t].y);
        }
      }
      for (std::size_t t = k; t < end; ++t)
        if (events[t].type == -1) active -= idx->objects[events[t].row].w;
      k = end;
    }
  }
  return Rcpp::List::create(Rcpp::Named("x") = double(best.x + idx->origin_x),
                            Rcpp::Named("y") = double(best.y + idx->origin_y),
                            Rcpp::Named("value") = double(best.value),
                            Rcpp::Named("angular_events") = double(n_events),
                            Rcpp::Named("confirming_queries") = double(n_confirmed));
}
