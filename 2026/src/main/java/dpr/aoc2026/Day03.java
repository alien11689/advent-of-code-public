package dpr.aoc2026;

import dpr.commons.Day;
import dpr.commons.Point2D;
import dpr.commons.Util;

import java.util.HashSet;
import java.util.List;
import java.util.Set;

public class Day03 implements Day {
    @Override
    public int dayNum() {
        return 3;
    }

    @Override
    public void execute() {
        var lines = Util.getNotEmptyLinesFromFile(dayNum(), "input.txt");
        System.out.println(part1(lines));
        System.out.println(part2(lines));
    }

    long part1(List<String> lines) {
        var points = readPoints(lines);
        List<Point2D> sorted = points.stream().sorted().toList();
        var squares = 0;
        for (int i = 0; i < sorted.size(); ++i) {
            var p1 = sorted.get(i);
            for (int j = i + 1; j < sorted.size(); ++j) {
                var p2 = sorted.get(j);
                if (p2.getY() != p1.getY()) {
                    break;
                }
                var dx = p2.getX() - p1.getX();
                if (points.contains(new Point2D(p1.getX(), p1.getY() + dx)) && points.contains(new Point2D(p2.getX(), p2.getY() + dx))) {
                    ++squares;
                }
            }
        }
        return squares;
    }

    private static Set<Point2D> readPoints(List<String> lines) {
        var points = new HashSet<Point2D>();
        for (int y = 0; y < lines.size(); ++y) {
            var line = lines.get(y);
            for (int x = 0; x < line.length(); ++x) {
                if (line.charAt(x) == '#') {
                    points.add(new Point2D(x, y));
                }
            }
        }
        return points;
    }

    long part2(List<String> lines) {
        var points = readPoints(lines);
        List<Point2D> sorted = points.stream().sorted().toList();
        var squares = 0;
        for (int i = 0; i < sorted.size(); ++i) {
            var p1 = sorted.get(i);
            for (int j = i + 1; j < sorted.size(); ++j) {
                var p2 = sorted.get(j);
                if (p2.getX() <= p1.getX()) {
                    continue;
                }
                var dx = p2.getX() - p1.getX();
                var dy = p2.getY() - p1.getY();
                if (points.contains(new Point2D(p1.getX() - dy, p1.getY() + dx)) && points.contains(new Point2D(p2.getX() - dy, p2.getY() + dx))) {
                    ++squares;
                }
            }
        }
        return squares;
    }

    static void main(String[] args) {
        new Day03().execute();
    }
}
