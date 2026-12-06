package dpr.aoc2026;

import dpr.commons.Pair;
import dpr.commons.Point2D;
import dpr.commons.Util;
import org.junit.jupiter.api.Test;

import java.util.HashMap;

import static org.junit.jupiter.api.Assertions.assertEquals;

class Day06Test {

    private final Day06 day = new Day06();

    @Test
    void part1And2() {
        var lines = Util.getNotEmptyLinesFromFile(day.dayNum(), "test1.txt");
        var points = new HashMap<String, Point2D>();
        points.put("1", new Point2D(11, 20));
        points.put("2", new Point2D(10, 22));
        points.put("3", new Point2D(12, 20));
        Pair<String, String> result = day.part1And2(lines, points, "7");
        assertEquals( "6", result.first());
        assertEquals("12,22", result.second());
    }

}