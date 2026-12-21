#include "shapes.hpp"
#include <vector>

namespace geo {
template <typename T>
concept Small = sizeof(T) <= 8;
}

static void grow(std::vector<int> &values) { values.push_back(1); }

int main() {
  std::vector<int> values;
  grow(values);
  geo::Square square(2.0);
  double total = geo::total_area(square);
  int n = 0;
#if 0
  never_compiled();
#endif
  if (total > n)
    goto done;
  return 0;
done:
  return 1;
}
