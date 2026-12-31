#ifndef DYSCO_DICTIONARY_H_
#define DYSCO_DICTIONARY_H_

#include <algorithm>
#include <bit>
#include <cassert>
#include <cstddef>
#include <limits>

#include "uvector.h"

namespace dyscostman {

class Dictionary {
 public:
  using value_t = float;
  using iterator = value_t*;
  using const_iterator = const value_t*;
  using symbol_t = unsigned;

  Dictionary() = default;

  explicit Dictionary(size_t size) : search_step_(std::bit_floor(size)), values_(size) {}

  void reserve(size_t size) { values_.reserve(size); }

  void resize(size_t size) {
    values_.resize(size);
    search_step_ = std::bit_floor(size);
  }

  /**
   * Returns an iterator pointing to the first element in the dictionary
   * that is not less than (i.e. greater or equal to) value. This method assumes
   * the dictionary is sorted, has at least size of 2 and has only unique
   * values.
   */
  inline const_iterator lower_bound(value_t val) const {
    return lower_bound_branchless_two_minimum(val);
  }

  /**
   * Like lower_bound_branchless, but with the loop unrolled once because
   * we know the dictionary's size is always at least of size 2, and one
   * more optimization.
   *
   * This is currently (2026) the fastest implementation, and is
   * about two times faster than lower_bound_two_minimum.
   */
  const_iterator lower_bound_branchless_two_minimum(value_t val) const {
    assert(values_.size() >= 2);

    const size_t n = values_.size();
    size_t step = search_step_;
    size_t pos = static_cast<size_t>(-1);

    while (step != 0) {
      const size_t probe = pos + step;
      if (probe < n && values_[probe] < val) pos = probe;
      step >>= 1;
    }

    return begin() + (pos + 1);
  }

  /**
   * Branchless version of lower_bound. Dictionary may not be empty.
   */
  const_iterator lower_bound_branchless(value_t val) const {
    assert(!empty());

    const size_t n = values_.size();
    size_t step = std::bit_floor(n);
    size_t pos = 0;

    while (step != 0) {
      const size_t probe = pos + step;
      if (probe < n && values_[probe] < val) pos = probe;
      step >>= 1;
    }

    return begin() + pos + (values_[pos] < val);
  }

  /**
   * This implementation is an evolution of @ref lower_bound_fast(), but
   * additionally assumes the dictionary has at least two elements, avoiding one
   * comparison.
   *
   * It might be interesting to try using Eytzinger's lay-out for further
   * improvement.
   */
  const_iterator lower_bound_two_minimum(value_t val) const {
    assert(values_.size() >= 2);
    size_t p = 0, q = values_.size();
    const size_t m = (p + q) / 2;
    if (values_[m] <= val)
      p = m;
    else
      q = m;
    while (p + 1 != q) {
      const size_t l = (p + q) / 2;
      if (values_[l] <= val)
        p = l;
      else
        q = l;
    }
    return (values_[p] < val) ? (values_.begin() + q) : (values_.begin() + p);
  }

  /**
   * Returns an iterator pointing to the first element in the dictionary
   * that is not less than (i.e. greater or equal to) value.
   *
   * This implementation turns out to be slightly faster than the
   * STL implementation. It performs 10.7 MB/s, vs. 9.0 MB/s for the
   * STL. 18% faster. Using "unsigned" instead of "size_t" is 5% slower.
   * (It's not a fair STL comparison, because this implementation
   * does not check for empty vector).
   */
  const_iterator lower_bound_one_minimum(value_t val) const {
    assert(!empty());
    size_t p = 0, q = values_.size();
    while (p + 1 != q) {
      size_t m = (p + q) / 2;
      if (values_[m] <= val)
        p = m;
      else
        q = m;
    }
    return (values_[p] < val) ? (values_.data() + q) : (values_.data() + p);
  }

  /**
   * Below is the first failed result of an attempt to beat the STL in
   * performance. It turns out to be 13% slower for larger dictionaries,
   * compared to the STL implementation that is used in the class
   * above. It performs 7.9 MB/s. 26% compared to the 'fastest' lower_bound.
   */
  const_iterator lower_bound_slow(value_t val) const {
    assert(!empty());
    const value_t *p = values_.data(), *q = p + values_.size();
    while (p + 1 != q) {
      // This is a bit inefficient, but (p + q)/2 was not allowed, because
      // operator+(ptr,ptr) is not allowed.
      const value_t* m = p + (q - p) / 2;
      if (*m <= val)
        p = m;
      else
        q = m;
    }
    return *p < val ? q : p;
  }

  symbol_t symbol(const_iterator iter) const {
    assert(values_.size() <= std::numeric_limits<symbol_t>::max());
    assert(iter >= begin());
    assert(iter < end());
    return static_cast<symbol_t>(iter - begin());
  }

  symbol_t largest_symbol() const {
    assert(values_.size() <= std::numeric_limits<symbol_t>::max());
    assert(!empty());
    return static_cast<symbol_t>(end() - begin() - 1);
  }

  iterator begin() { return values_.data(); }
  const_iterator begin() const { return values_.data(); }
  iterator end() { return values_.data() + values_.size(); }
  const_iterator end() const { return values_.data() + values_.size(); }
  value_t value(const_iterator iter) const { return *iter; }
  value_t value(symbol_t sym) const { return values_[sym]; }
  bool empty() const { return values_.empty(); }
  size_t size() const { return values_.size(); }

  value_t largest_value() const {
    assert(!empty());
    return values_.back();
  }
  value_t smallest_value() const {
    assert(!empty());
    return values_.front();
  }

 private:
  size_t search_step_;
  aocommon::UVector<value_t> values_;
};

}  // namespace dyscostman

#endif
