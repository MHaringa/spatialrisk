#include <Rcpp.h>
#include <algorithm>
#include <cmath>
#include <limits>

// [[Rcpp::export]]
bool xy_polygons_cpp(Rcpp::List geometry) {
  for (SEXP feature : geometry) {
    if (!Rf_inherits(feature, "XY") ||
        !(Rf_inherits(feature, "POLYGON") || Rf_inherits(feature, "MULTIPOLYGON")))
      return false;
  }
  return true;
}

// [[Rcpp::export]]
Rcpp::NumericVector enclosing_radii_cpp(Rcpp::List geometry,
                                       Rcpp::NumericMatrix centres,
                                       double metres) {
  if (centres.nrow() != geometry.size() || centres.ncol() != 2)
    Rcpp::stop("Expected one XY centre per polygon.");

  Rcpp::NumericVector radii(geometry.size());
  for (int i = 0; i < geometry.size(); ++i) {
    if (i % 1024 == 0) Rcpp::checkUserInterrupt();
    const double x = centres(i, 0), y = centres(i, 1);
    double max_squared = 0, scale = 1;

    // Visit every ring in place, without constructing a vertex table.
    auto scan_polygon = [&](const Rcpp::List& polygon) {
      for (SEXP ring : polygon) {
        Rcpp::NumericMatrix xy(ring);
        if (xy.ncol() != 2) Rcpp::stop("Expected two-dimensional vertices.");
        for (int j = 0; j < xy.nrow(); ++j) {
          const double dx = (xy(j, 0) - x) * metres;
          const double dy = (xy(j, 1) - y) * metres;
          const double squared = dx * dx + dy * dy;
          if (!std::isfinite(squared))
            Rcpp::stop("Non-finite vertex distance in enclosing disk.");
          max_squared = std::max(max_squared, squared);
          scale = std::max(scale, std::abs(xy(j, 0) * metres));
          scale = std::max(scale, std::abs(xy(j, 1) * metres));
        }
      }
    };
    Rcpp::List feature = geometry[i];
    if (feature.inherits("POLYGON")) {
      scan_polygon(feature);
    } else {
      for (SEXP part : feature) scan_polygon(Rcpp::List(part));
    }
    const double radius = std::sqrt(max_squared);
    radii[i] = radius + 32 * std::numeric_limits<double>::epsilon() *
      std::max(radius, scale);
  }
  return radii;
}
