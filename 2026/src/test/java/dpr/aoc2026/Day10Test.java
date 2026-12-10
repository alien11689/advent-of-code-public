package dpr.aoc2026;

import dpr.commons.Util;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;

class Day10Test {

    private final Day10 day = new Day10();

    @Test
    void part1() {
        var lines = Util.getLinesFromFile(day.dayNum(), "test1.txt");
        assertEquals(48384L, day.part1And2(lines).first());
    }

    @Test
    void part2() {
        var lines = Util.getLinesFromFile(day.dayNum(), "test1.txt");
        assertEquals(21L * 16 * 34, day.part1And2(lines).second());
    }

}