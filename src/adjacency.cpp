#include <algorithm>
#include <numeric>
#include <vector>

#include <cpp11.hpp>

// Finds the points within a distance of each point, other than itself. Points
// are swept from left to right, so each is only compared with those that are
// near it across the map. This doesn't rely on the points being on one lattice,
// as hexagons of different landmasses might not be.
//
// Returns the numbers (from 1) of the points near each point, in order.
[[cpp11::register]]
cpp11::writable::list nearby_points(cpp11::doubles_matrix<> xy, double distance) {
  const int n = xy.nrow();
  std::vector<double> x(n);
  std::vector<double> y(n);
  for (int i = 0; i < n; ++i) {
    x[i] = xy(i, 0);
    y[i] = xy(i, 1);
  }
  std::vector<int> order(n);
  std::iota(order.begin(), order.end(), 0);
  std::sort(order.begin(), order.end(), [&](int a, int b) { return x[a] < x[b]; });

  std::vector<std::vector<int>> near(n);
  for (int k = 0; k < n; ++k) {
    const int i = order[k];
    for (int l = k + 1; l < n && x[order[l]] - x[i] <= distance; ++l) {
      const int j = order[l];
      const double dx = x[j] - x[i];
      const double dy = y[j] - y[i];
      if (dx * dx + dy * dy <= distance * distance) {
        near[i].push_back(j + 1);
        near[j].push_back(i + 1);
      }
    }
  }

  cpp11::writable::list result(static_cast<R_xlen_t>(n));
  for (int i = 0; i < n; ++i) {
    std::sort(near[i].begin(), near[i].end());
    result[i] = cpp11::writable::integers(near[i].begin(), near[i].end());
  }
  return result;
}
