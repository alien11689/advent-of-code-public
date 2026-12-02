package dpr.aoc2026;

import static org.junit.jupiter.api.Assertions.assertEquals;

import org.junit.jupiter.api.Test;

import dpr.commons.Util;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;

class Day02Test {

    private final Day02 day = new Day02();

    @ParameterizedTest
    @CsvSource({
            "obbvb,16",
            "roygbv,11",
            "vbgyor,30",
            "vvvvvv,35",
    })
    void part1(String input, long expected) {
        assertEquals(expected, day.part1(input));
    }

    @ParameterizedTest
    @CsvSource({
            "rybryb,32",
            "vrvbvg,33",
            "groovyyoyo,55",
            "roygbvroygbvroygbv,103",
    })
    void part2(String input, long expected) {
        assertEquals(expected, day.part2(input));
    }

}