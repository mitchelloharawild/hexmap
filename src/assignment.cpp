#include <cmath>
#include <limits>
#include <vector>

#include <cpp11.hpp>

// Assigns each row of a cost matrix to a column with the least total cost,
// with exactly capacity[j] rows assigned to column j (the transport problem).
// With as many columns as rows, each of capacity 1, this is the linear sum
// assignment problem.
//
// Rows are added one at a time by shortest augmenting paths. The new row takes
// a place in some column, whose row moves to another column, and so on until a
// column with a free place is reached, along the path that adds the least cost.
// The paths are found by Dijkstra's algorithm on the reduced costs
// cost[i, j] - row_price[i] - column_price[j], which the prices keep from being
// negative, and 0 for the assigned pairs.
//
// See Jonker & Volgenant (1987) <doi:10.1007/BF02278710> and Crouse (2016)
// <doi:10.1109/TAES.2016.140952>.
//
// Returns the column (from 1) of each row.
[[cpp11::register]]
cpp11::writable::integers solve_transport(cpp11::doubles_matrix<> cost,
                                          cpp11::integers capacity) {
  const int n_row = cost.nrow();
  const int n_col = cost.ncol();
  const double infinity = std::numeric_limits<double>::infinity();

  double places = 0;
  for (int size : capacity) {
    if (size == NA_INTEGER || size < 0) {
      cpp11::stop("The capacities must be whole numbers from 0 upwards.");
    }
    places += size;
  }
  if (capacity.size() != n_col || places != n_row) {
    cpp11::stop("The capacities of the columns must add up to the number of rows.");
  }

  // The costs of each row are read together, so are stored together
  std::vector<double> costs(static_cast<std::size_t>(n_row) * n_col);
  for (int j = 0; j < n_col; ++j) {
    for (int i = 0; i < n_row; ++i) {
      const double value = cost(i, j);
      if (!std::isfinite(value)) {
        cpp11::stop("The costs of an assignment must be finite numbers.");
      }
      costs[static_cast<std::size_t>(i) * n_col + j] = value;
    }
  }
  auto row_costs = [&](int i) {
    return costs.data() + static_cast<std::size_t>(i) * n_col;
  };

  std::vector<int> column(n_row, -1);              // the column of each row
  std::vector<std::vector<int>> members(n_col);    // the rows of each column
  auto has_place = [&](int j) {
    return static_cast<int>(members[j].size()) < capacity[j];
  };

  // Start with the prices of the cheapest row of each column, then the cheapest
  // column of each row, which most rows can take if it still has a place
  std::vector<double> row_price(n_row);
  std::vector<double> column_price(n_col, infinity);
  for (int i = 0; i < n_row; ++i) {
    const double* c = row_costs(i);
    for (int j = 0; j < n_col; ++j) {
      if (c[j] < column_price[j]) column_price[j] = c[j];
    }
  }
  for (int i = 0; i < n_row; ++i) {
    const double* c = row_costs(i);
    int cheapest = -1;
    double lowest = infinity;
    for (int j = 0; j < n_col; ++j) {
      if (capacity[j] > 0 && c[j] - column_price[j] < lowest) {
        lowest = c[j] - column_price[j];
        cheapest = j;
      }
    }
    row_price[i] = lowest;
    if (has_place(cheapest)) {
      column[i] = cheapest;
      members[cheapest].push_back(i);
    }
  }

  std::vector<double> distance(n_col);  // the cost of the path to each column
  std::vector<int> through(n_col);      // the row that would move to it
  std::vector<int> waiting;             // the columns that aren't reached yet
  std::vector<int> reached;             // the full columns that are
  for (int start = 0; start < n_row; ++start) {
    if (column[start] >= 0) continue;
    cpp11::check_user_interrupt();

    distance.assign(n_col, infinity);
    waiting.clear();
    reached.clear();
    for (int j = 0; j < n_col; ++j) {
      if (capacity[j] > 0) waiting.push_back(j);
    }

    // Extends the paths from row i, which costs `so_far` to free
    auto extend = [&](int i, double so_far) {
      const double* c = row_costs(i);
      const double offset = so_far - row_price[i];
      for (int j : waiting) {
        const double along = offset + c[j] - column_price[j];
        if (along < distance[j]) {
          distance[j] = along;
          through[j] = i;
        }
      }
    };

    // Reach columns in order of distance, until one has a place
    extend(start, 0);
    int last = -1;
    while (true) {
      std::size_t nearest = 0;
      for (std::size_t k = 1; k < waiting.size(); ++k) {
        if (distance[waiting[k]] < distance[waiting[nearest]]) nearest = k;
      }
      last = waiting[nearest];
      if (has_place(last)) break;
      waiting[nearest] = waiting.back();
      waiting.pop_back();
      reached.push_back(last);
      for (int i : members[last]) extend(i, distance[last]);
    }

    // Update the prices, so that the reduced costs along the path are 0
    const double total = distance[last];
    row_price[start] += total;
    for (int j : reached) {
      const double change = total - distance[j];
      column_price[j] -= change;
      for (int i : members[j]) row_price[i] += change;
    }

    // Move the rows along the path, back from its last column
    int to = last;
    while (true) {
      const int i = through[to];
      const int from = column[i];
      members[to].push_back(i);
      column[i] = to;
      if (from < 0) break;
      std::vector<int>& left = members[from];
      for (std::size_t k = 0; k < left.size(); ++k) {
        if (left[k] == i) {
          left[k] = left.back();
          left.pop_back();
          break;
        }
      }
      to = from;
    }
  }

  cpp11::writable::integers result(static_cast<R_xlen_t>(n_row));
  for (int i = 0; i < n_row; ++i) result[i] = column[i] + 1;
  return result;
}
