#include "shapes.hpp"

namespace geo {

double Square::area() const { return side_ * side_; }

double total_area(const Shape &shape) { return shape.area(); }

} // namespace geo
