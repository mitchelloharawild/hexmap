#include <algorithm>
#include <cmath>
#include <cstdint>
#include <limits>
#include <utility>
#include <vector>

#include <cpp11.hpp>
#include <R_ext/Random.h>

namespace {

// Uses R's random numbers while it exists. The state of the generator is also
// saved when an interrupt or error leaves the function, so that later random
// numbers carry on from there.
class RandomState {
public:
  RandomState() { GetRNGstate(); }
  ~RandomState() { PutRNGstate(); }
  RandomState(const RandomState&) = delete;
  RandomState& operator=(const RandomState&) = delete;
};

// A random index from 0 to n - 1, with the same draws as sample.int(n, 1)
int random_index(std::size_t n) {
  return static_cast<int>(R_unif_index(static_cast<double>(n)));
}

// The hexagons of a landmass split between pieces, with everything that the
// cost of the split needs (see anneal_borders() in R/map-repair.R). Swapping
// two hexagons only updates what the swap changes: the hexagon edges around
// the two hexagons, the centres of their pieces, and the gaps to the pieces
// they should touch but don't.
//
// Hexagons and pieces are numbered from 0 here.
class Arrangement {
public:
  // The piece of each hexagon
  std::vector<int> label;

  Arrangement(cpp11::integers labels, cpp11::list neighbours,
              cpp11::doubles_matrix<> xy, cpp11::logicals_matrix<> should_touch,
              cpp11::logicals_matrix<> swappable, cpp11::doubles_matrix<> cost,
              double contact, double compactness, double position)
      : n_(labels.size()), n_piece_(should_touch.nrow()), contact_(contact),
        compactness_(compactness), position_(position), has_cost_(cost.nrow() > 0) {
    label.resize(n_);
    x_.resize(n_);
    y_.resize(n_);
    members_.resize(n_piece_);
    for (int i = 0; i < n_; ++i) {
      label[i] = labels[i] - 1;
      x_[i] = xy(i, 0);
      y_[i] = xy(i, 1);
      members_[label[i]].push_back(i);
    }
    read_adjacency(neighbours);

    should_touch_.resize(n_piece_ * n_piece_);
    swappable_.resize(n_piece_ * n_piece_);
    for (int q = 0; q < n_piece_; ++q) {
      for (int p = 0; p < n_piece_; ++p) {
        should_touch_[pair(p, q)] = should_touch(p, q) == TRUE;
        swappable_[pair(p, q)] = swappable(p, q) == TRUE;
        if (p < q && should_touch_[pair(p, q)]) wanted_.push_back({p, q});
      }
    }
    if (has_cost_) {
      cost_.resize(static_cast<std::size_t>(n_) * n_piece_);
      for (int p = 0; p < n_piece_; ++p) {
        for (int i = 0; i < n_; ++i) cost_[cost_index(i, p)] = cost(i, p);
      }
    }

    // The state that swaps update
    edges_.assign(n_piece_ * n_piece_, 0);
    missing_ = static_cast<int>(wanted_.size());
    for (int i = 0; i < n_; ++i) {
      for (int k : adjacent_[i]) {
        if (i < k) add_edges(label[i], label[k], 1);
      }
      if (has_cost_) placed_ += cost_[cost_index(i, label[i])];
    }
    sum_x_.assign(n_piece_, 0);
    sum_y_.assign(n_piece_, 0);
    for (int i = 0; i < n_; ++i) {
      sum_x_[label[i]] += x_[i];
      sum_y_[label[i]] += y_[i];
    }
    start_x_ = sum_x_;
    start_y_ = sum_y_;
    gap_.assign(wanted_.size(), 0);
    for (std::size_t k = 0; k < wanted_.size(); ++k) gap_[k] = find_gap(k);
    parts_.resize(n_piece_);
    seen_.assign(n_, 0);
    for (int p = 0; p < n_piece_; ++p) parts_[p] = count_parts(p);
  }

  int size() const { return n_; }

  // Whether any two pieces that may swap hexagons touch
  bool can_swap() const {
    for (int p = 0; p < n_piece_; ++p) {
      for (int q = 0; q < n_piece_; ++q) {
        if (p != q && edges_[pair(p, q)] > 0 && swappable_[pair(p, q)]) return true;
      }
    }
    return false;
  }

  // The cost of the arrangement, including the contacts that are wrong
  double cost() const {
    double wrong = wrong_;
    if (missing_ > 0) {
      for (double gap : gap_) wrong += gap;
    }
    double arrangement;
    if (has_cost_) {
      arrangement = placed_;
    } else {
      double drift = 0;
      for (int p = 0; p < n_piece_; ++p) {
        const double dx = sum_x_[p] - start_x_[p];
        const double dy = sum_y_[p] - start_y_[p];
        if (!members_[p].empty()) drift += (dx * dx + dy * dy) / members_[p].size();
      }
      arrangement = compactness_ * cut_ + position_ * drift;
    }
    return contact_ * wrong + arrangement;
  }

  // Swaps a random hexagon on a border with one of the piece across it that
  // touches the first hexagon's piece. Returns whether there was a swap, which
  // undo() reverses: there is none if the hexagon isn't on a border, or if it
  // would split a piece into more parts.
  bool swap_random() {
    const int i = random_index(n_);
    const int a = label[i];
    choice_.clear();
    for (int k : adjacent_[i]) {
      if (label[k] != a && swappable_[pair(label[k], a)]) choice_.push_back(k);
    }
    if (choice_.empty()) return false;
    const int b = label[choice_[random_index(choice_.size())]];

    choice_.clear();
    for (int k : members_[b]) {
      if (touches(k, a, -1)) choice_.push_back(k);
    }
    const int j = choice_[random_index(choice_.size())];

    // Usually the hexagons around i and j show that both pieces stay whole:
    // the piece that loses a hexagon still joins up around it, and gets a
    // hexagon that touches the rest of it. Otherwise, count their parts.
    const bool whole = parts_[a] == 1 && parts_[b] == 1 &&
      joined_around(i, a) && touches(j, a, i) &&
      joined_around(j, b) && touches(i, b, j);

    last_ = {i, j, a, b, parts_[a], parts_[b], sum_x_[a], sum_y_[a],
             sum_x_[b], sum_y_[b], placed_};
    exchange(i, j);
    if (!whole) {
      parts_[a] = count_parts(a);
      parts_[b] = count_parts(b);
      if (parts_[a] > last_.parts_a || parts_[b] > last_.parts_b) {
        last_gaps_.clear();
        undo();
        return false;
      }
    }

    sum_x_[a] += x_[j] - x_[i];
    sum_y_[a] += y_[j] - y_[i];
    sum_x_[b] += x_[i] - x_[j];
    sum_y_[b] += y_[i] - y_[j];
    if (has_cost_) {
      placed_ += cost_[cost_index(i, b)] + cost_[cost_index(j, a)] -
        cost_[cost_index(i, a)] - cost_[cost_index(j, b)];
    }
    // Only the gaps of these pieces can have changed
    last_gaps_.clear();
    for (std::size_t k = 0; k < wanted_.size(); ++k) {
      const int p = wanted_[k].first;
      const int q = wanted_[k].second;
      if (p != a && p != b && q != a && q != b) continue;
      if (gap_[k] == 0 && edges_[pair(p, q)] > 0) continue;
      last_gaps_.push_back({k, gap_[k]});
      gap_[k] = find_gap(k);
    }
    return true;
  }

  // Reverses the last swap
  void undo() {
    exchange(last_.j, last_.i);
    parts_[last_.a] = last_.parts_a;
    parts_[last_.b] = last_.parts_b;
    // These are restored rather than subtracted, so that rounding errors don't
    // build up over the swaps that are refused
    sum_x_[last_.a] = last_.x_a;
    sum_y_[last_.a] = last_.y_a;
    sum_x_[last_.b] = last_.x_b;
    sum_y_[last_.b] = last_.y_b;
    placed_ = last_.placed;
    for (const auto& gap : last_gaps_) gap_[gap.first] = gap.second;
  }

private:
  struct Swap {
    int i, j, a, b, parts_a, parts_b;
    double x_a, y_a, x_b, y_b, placed;
  };

  int n_, n_piece_;
  double contact_, compactness_, position_;
  bool has_cost_;
  std::vector<double> x_, y_;
  std::vector<std::vector<int>> adjacent_;
  // For the neighbours of each hexagon (as bits), which of them each touches
  std::vector<std::vector<std::uint32_t>> linked_;
  std::vector<char> should_touch_, swappable_;
  std::vector<double> cost_;
  std::vector<std::pair<int, int>> wanted_;  // the pieces that should touch

  std::vector<std::vector<int>> members_;    // hexagons of each piece, in order
  std::vector<int> edges_;                   // hexagon edges between pieces
  int cut_ = 0;                              // all hexagon edges between pieces
  double wrong_ = 0;                         // contacts that shouldn't be
  int missing_ = 0;                          // contacts that should be
  std::vector<double> gap_;                  // and how far apart they are
  std::vector<double> sum_x_, sum_y_, start_x_, start_y_;
  std::vector<int> parts_;                   // contiguous parts of each piece
  double placed_ = 0;                        // the total of cost_

  Swap last_;
  std::vector<std::pair<std::size_t, double>> last_gaps_;
  std::vector<int> choice_, queue_, seen_;
  int search_ = 0;

  int pair(int p, int q) const { return p + q * n_piece_; }
  std::size_t cost_index(int i, int p) const {
    return i + static_cast<std::size_t>(p) * n_;
  }

  void read_adjacency(cpp11::list neighbours) {
    adjacent_.resize(n_);
    linked_.resize(n_);
    for (int i = 0; i < n_; ++i) {
      for (int k : cpp11::integers(neighbours[i])) adjacent_[i].push_back(k - 1);
      if (adjacent_[i].size() > 32) cpp11::stop("A hexagon has too many neighbours.");
    }
    for (int i = 0; i < n_; ++i) {
      for (int k : adjacent_[i]) {
        std::uint32_t links = 0;
        for (std::size_t s = 0; s < adjacent_[i].size(); ++s) {
          const std::vector<int>& near = adjacent_[k];
          if (std::find(near.begin(), near.end(), adjacent_[i][s]) != near.end()) {
            links |= std::uint32_t(1) << s;
          }
        }
        linked_[i].push_back(links);
      }
    }
  }

  // Changes the number of hexagon edges between two pieces. Pieces that touch
  // but shouldn't count once, and a half for each edge between them.
  void add_edges(int p, int q, int change) {
    if (p == q) return;
    const int before = edges_[pair(p, q)];
    const int after = before + change;
    edges_[pair(p, q)] = after;
    edges_[pair(q, p)] = after;
    cut_ += change;
    const int touching = (after > 0) - (before > 0);
    if (should_touch_[pair(p, q)]) {
      missing_ -= touching;
    } else {
      wrong_ += touching + 0.5 * change;
    }
  }

  void set_label(int i, int to) {
    const int from = label[i];
    for (int k : adjacent_[i]) add_edges(from, label[k], -1);
    label[i] = to;
    for (int k : adjacent_[i]) add_edges(to, label[k], 1);
  }

  // Swaps the pieces of hexagons i and j
  void exchange(int i, int j) {
    const int a = label[i];
    const int b = label[j];
    set_label(i, b);
    set_label(j, a);
    replace_member(members_[a], i, j);
    replace_member(members_[b], j, i);
  }

  static void replace_member(std::vector<int>& members, int from, int to) {
    members.erase(std::lower_bound(members.begin(), members.end(), from));
    members.insert(std::lower_bound(members.begin(), members.end(), to), to);
  }

  // Whether hexagon i has a neighbour in piece p, other than one hexagon
  bool touches(int i, int p, int other) const {
    for (int k : adjacent_[i]) {
      if (label[k] == p && k != other) return true;
    }
    return false;
  }

  // Whether the neighbours of hexagon i in piece p are joined to each other
  // without it (and there are some), so that p stays whole if it loses i
  bool joined_around(int i, int p) const {
    std::uint32_t inside = 0;
    for (std::size_t s = 0; s < adjacent_[i].size(); ++s) {
      if (label[adjacent_[i][s]] == p) inside |= std::uint32_t(1) << s;
    }
    if (inside == 0) return false;
    std::uint32_t joined = inside & (~inside + 1);  // the first of them
    while (true) {
      std::uint32_t reach = joined;
      for (std::size_t s = 0; s < adjacent_[i].size(); ++s) {
        if (joined >> s & 1) reach |= linked_[i][s] & inside;
      }
      if (reach == joined) return joined == inside;
      joined = reach;
    }
  }

  // The number of contiguous parts of piece p, by searching all of it
  int count_parts(int p) {
    int parts = 0;
    ++search_;
    for (int start : members_[p]) {
      if (seen_[start] == search_) continue;
      ++parts;
      seen_[start] = search_;
      queue_.assign(1, start);
      while (!queue_.empty()) {
        const int i = queue_.back();
        queue_.pop_back();
        for (int k : adjacent_[i]) {
          if (label[k] == p && seen_[k] != search_) {
            seen_[k] = search_;
            queue_.push_back(k);
          }
        }
      }
    }
    return parts;
  }

  // The distance between two pieces that should touch, or 0 if they do
  double find_gap(std::size_t k) const {
    const int p = wanted_[k].first;
    const int q = wanted_[k].second;
    if (edges_[pair(p, q)] > 0) return 0;
    double nearest = std::numeric_limits<double>::infinity();
    for (int i : members_[p]) {
      for (int j : members_[q]) {
        const double dx = x_[i] - x_[j];
        const double dy = y_[i] - y_[j];
        nearest = std::min(nearest, dx * dx + dy * dy);
      }
    }
    return std::sqrt(nearest);
  }
};

// The typical (median absolute) change in cost of random swaps from an
// arrangement, over the given number of tries, or 0 if none of them can be made
double typical_change(Arrangement pieces, std::int64_t tries) {
  const double cost = pieces.cost();
  std::vector<double> change;
  for (std::int64_t k = 0; k < tries; ++k) {
    if (!pieces.swap_random()) continue;
    change.push_back(std::fabs(pieces.cost() - cost));
    pieces.undo();
  }
  if (change.empty()) return 0;
  const auto middle = change.begin() + change.size() / 2;
  std::nth_element(change.begin(), middle, change.end());
  return *middle;
}

}  // namespace

// Rearranges the pieces of hexagons by simulated annealing: random swaps are
// kept if they lower the cost, or else with a probability that falls with the
// temperature, which goes linearly to 0. See anneal_borders() in
// R/map-repair.R for the arguments; cost has no rows if the layout doesn't
// give one.
//
// A higher temperature can undo larger mistakes of the layout, and a lower one
// tidies the borders better. Which is best differs between maps, and the units
// of the cost differ between layouts. So the arrangement is annealed several
// times from the start, from a tenth of the typical change in cost of a swap up
// to all of it.
//
// Returns the piece of each hexagon in the arrangement with the lowest cost.
[[cpp11::register]]
cpp11::writable::integers anneal_swaps(cpp11::integers label, cpp11::list adjacent,
                                       cpp11::doubles_matrix<> xy,
                                       cpp11::logicals_matrix<> neighbour,
                                       cpp11::logicals_matrix<> swappable,
                                       cpp11::doubles_matrix<> cost,
                                       double iterations, double contact,
                                       double compactness, double position) {
  const Arrangement start(label, adjacent, xy, neighbour, swappable, cost, contact,
                          compactness, position);
  std::vector<int> best = start.label;

  if (iterations >= 1 && start.can_swap()) {
    RandomState random;
    // Costs are updated by each swap, so are equal up to rounding error
    const double rounding = 1e-9;
    const int n_run = 10;
    const std::int64_t n_iter = static_cast<std::int64_t>(iterations);
    const double typical = typical_change(start, 10 * static_cast<std::int64_t>(start.size()));
    double lowest = start.cost();
    for (int run = 1; run <= n_run; ++run) {
      Arrangement pieces = start;
      double current = pieces.cost();
      for (std::int64_t iter = 1; iter <= n_iter; ++iter) {
        if (iter % 1000 == 0) cpp11::check_user_interrupt();
        if (!pieces.swap_random()) continue;
        const double temperature =
          typical * run / n_run * (1 - iter / static_cast<double>(n_iter));
        const double proposed = pieces.cost();
        if (proposed <= current + rounding ||
            unif_rand() < std::exp((current - proposed) / temperature)) {
          current = proposed;
          if (current < lowest - rounding) {
            best = pieces.label;
            lowest = current;
          }
        } else {
          pieces.undo();
        }
      }
    }
  }

  cpp11::writable::integers result(static_cast<R_xlen_t>(best.size()));
  for (std::size_t i = 0; i < best.size(); ++i) result[i] = best[i] + 1;
  return result;
}
