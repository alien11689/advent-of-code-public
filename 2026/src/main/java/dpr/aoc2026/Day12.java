package dpr.aoc2026;

import dpr.commons.Day;
import dpr.commons.Util;

import java.util.List;

public class Day12 implements Day {
    @Override
    public int dayNum() {
        return 12;
    }

    @Override
    public void execute() {
        var lines = Util.getNotEmptyLinesFromFile(dayNum(), "input.txt");
        System.out.println(part1(lines));
    }

    long part1(List<String> lines) {
        return 0;
    }

    static void main(String[] args) {
        new Day12().execute();
    }
}
