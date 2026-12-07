package dpr.aoc2026;

import static org.junit.jupiter.api.Assertions.assertEquals;

import org.junit.jupiter.api.Test;

import dpr.commons.Util;

import java.util.Set;

class Day07Test {

    private final Day07 day = new Day07();

    @Test
    void part1() {
        var lines = Util.getNotEmptyLinesFromFile(day.dayNum(), "test1.txt");
        assertEquals("10185,13797", day.part1And2(lines, Set.of("SHOVEL")).get("SHOVEL"));
    }
}