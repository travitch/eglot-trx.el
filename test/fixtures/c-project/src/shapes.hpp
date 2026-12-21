#pragma once

namespace geo {

class Shape {
public:
  virtual ~Shape() = default;
  virtual double area() const = 0;
};

class Square : public Shape {
public:
  explicit Square(double side) : side_(side) {}
  double area() const override;

private:
  double side_;
};

double total_area(const Shape &shape);

} // namespace geo
