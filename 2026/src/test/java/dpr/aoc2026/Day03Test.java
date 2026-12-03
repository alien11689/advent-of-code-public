package dpr.aoc2026;

import static org.junit.jupiter.api.Assertions.assertEquals;

import org.junit.jupiter.api.Test;

import dpr.commons.Util;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;

class Day03Test {

    private final Day03 day = new Day03();

    @ParameterizedTest
    @CsvSource({
            "test1.txt,1",
            "test2.txt,1",
            "test3.txt,1",
            "test4.txt,1",
            "test5.txt,2",
            "test6.txt,2",
            "test7.txt,2",
            "test8.txt,2",
            "test9.txt,5",
            "test10.txt,30",
    })
    void part1(String filename, long expected) {
        var lines = Util.getNotEmptyLinesFromFile(day.dayNum(), filename);
        assertEquals(expected, day.part1(lines));
    }

    @ParameterizedTest
    @CsvSource({
            "test11.txt,1",
            "test12.txt,1",
            "test13.txt,1",
            "test14.txt,1",
            "test15.txt,6",
            "test16.txt,6",
            "test17.txt,5",
            "test18.txt,196",
    })
    void part2(String filename, long expected) {
        var lines = Util.getNotEmptyLinesFromFile(day.dayNum(), filename);
        assertEquals(expected, day.part2(lines));
    }
}