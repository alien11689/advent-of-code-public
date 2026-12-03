package dpr.aoc2026;

import dpr.commons.Day;
import dpr.commons.Util;

import java.util.List;

public class Day10 implements Day {
    @Override
    public int dayNum() {
        return 10;
    }

    @Override
    public void execute() {
        var lines = Util.getNotEmptyLinesFromFile(dayNum(), "input.txt");
        System.out.println(part1(lines));
        System.out.println(part2(lines));
    }

    long part1(List<String> lines) {
        return 0;
    }

    long part2(List<String> lines) {
        return 0;
    }

    static void main(String[] args) {
        new Day10().execute();
    }
}
