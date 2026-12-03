package dpr.aoc2026;

import dpr.commons.Day;
import dpr.commons.Util;

import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

public class Day01 implements Day {
    @Override
    public int dayNum() {
        return 1;
    }

    @Override
    public void execute() {
        var lines = Util.getNotEmptyLinesFromFile(dayNum(), "input.txt");
        var counter = createCounter(lines);
        System.out.println(part1(counter));
        System.out.println(part2(counter));
    }

    long part1(Map<Integer, Integer> counter) {
        return calculateProductOf3(counter, (e1, e2) -> e2.getValue().compareTo(e1.getValue()));
    }

    long part2(Map<Integer, Integer> counter) {
        return calculateProductOf3(counter, Map.Entry.comparingByValue());
    }

    private static Integer calculateProductOf3(Map<Integer, Integer> counter, Comparator<Map.Entry<Integer, Integer>> comparator) {
        return counter.entrySet().stream().sorted(comparator)
                .limit(3)
                .map(Map.Entry::getKey)
                .reduce(1, (a, b) -> a * b);
    }

    static Map<Integer, Integer> createCounter(List<String> lines) {
        var counter = new HashMap<Integer, Integer>();
        lines.stream()
                .map(Integer::parseInt)
                .forEach(i -> counter.put(i, counter.getOrDefault(i, 0) + 1));
        return counter;
    }

    static void main(String[] args) {
        new Day01().execute();
    }
}
