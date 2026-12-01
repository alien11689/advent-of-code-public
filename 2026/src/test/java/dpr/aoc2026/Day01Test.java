package dpr.aoc2026;

import static org.junit.jupiter.api.Assertions.assertEquals;

import org.junit.jupiter.api.Test;

import dpr.commons.Util;

class Day01Test {

    private final Day01 day = new Day01();

    @Test
    void part1() {
        var lines = Util.getNotEmptyLinesFromFile(day.dayNum(), "test1.txt");
        var counter = Day01.createCounter(lines);
        assertEquals(186276, day.part1(counter));
    }

    @Test
    void part2() {
        var lines = Util.getNotEmptyLinesFromFile(day.dayNum(), "test1.txt");
        var counter = Day01.createCounter(lines);
        assertEquals(193050, day.part2(counter));
    }

}