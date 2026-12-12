package dpr.aoc2026;

import dpr.commons.Util;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;

class Day12Test {

    private final Day12 day = new Day12();

    @Test
    void part1() {
        var lines = Util.getLinesFromFile(day.dayNum(), "test1.txt");
        assertEquals(19472200L, day.part1(lines, 9));
    }

    @Test
    void part1OneLevel() {
        var lines = Util.getLinesFromFile(day.dayNum(), "test1.txt");
        assertEquals(40L, day.part1(lines, 1));
    }

    @Test
    void part2OneLevel() {
        var lines = Util.getLinesFromFile(day.dayNum(), "test1.txt");
        assertEquals(222L, day.part1(lines, 2));
    }

}