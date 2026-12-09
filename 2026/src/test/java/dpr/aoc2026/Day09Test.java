package dpr.aoc2026;

import static org.junit.jupiter.api.Assertions.assertEquals;

import org.junit.jupiter.api.Test;

import dpr.commons.Util;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;

class Day09Test {

    private final Day09 day = new Day09();

    @ParameterizedTest
    @CsvSource({
            "test1.txt,290521",
            "test2.txt,50104",
            "test3.txt,1853455",
    })
    void part1(String filename, long expected) {
        var lines = Util.getNotEmptyLinesFromFile(day.dayNum(), filename);
        assertEquals(expected, day.part1(lines));
    }

    @ParameterizedTest
    @CsvSource({
            "test1.txt,662985",
            "test2.txt,50104",
            "test3.txt,2663193",
    })
    void part2(String filename, long expected) {
        var lines = Util.getNotEmptyLinesFromFile(day.dayNum(), filename);
        assertEquals(expected, day.part2(lines));
    }

}