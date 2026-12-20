package demo;

public class Circle extends Base implements Shape {
    private double radius;
    private String name;

    public Circle(double radius) {
        this.radius = radius;
    }

    @Override
    public double area() {
        return Math.PI * radius * radius;
    }

    @Override
    public String describe() {
        String s = "Circle " + name;
        return s.toUpperCase();
    }
}
