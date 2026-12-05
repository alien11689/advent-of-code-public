package dpr.aoc2026;

import dpr.commons.Day;
import dpr.commons.Util;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.stream.Collectors;

public class Day04 implements Day {
    @Override
    public int dayNum() {
        return 4;
    }

    @Override
    public void execute() {
        var lines = Util.getNotEmptyLinesFromFile(dayNum(), "input.txt");
        System.out.println(part1(lines));
        System.out.println(part2(lines));
    }

    long part1(List<String> lines) {
        var count = 0L;
        for (String line : lines) {
            count += countMinimalPattern(line);
        }
        return count;
    }

    private long countMinimalPattern(String line) {
        var stable = new HashMap<Character, List<Integer>>();
        for (int i = 0; i < line.length(); ++i) {
            var c = line.charAt(i);
            if (c != '?') {
                stable.computeIfAbsent(c, k -> new ArrayList<>()).add(i);
            }
        }
        if (stable.size() < 2) {
            return 1;
        } else {
            all:
            for (int patternSize = stable.size(); patternSize <= line.length(); ++patternSize) {
                var pattern = new HashMap<Integer, Character>();
                for (var characterListEntry : stable.entrySet()) {
                    for (int index : characterListEntry.getValue()) {
                        var indexInPattern = index % patternSize;
                        if (!pattern.containsKey(indexInPattern)) {
                            pattern.put(indexInPattern, characterListEntry.getKey());
                        } else if (pattern.get(indexInPattern) != characterListEntry.getKey()) {
                            continue all;
                        }
                    }
                }
                return patternSize;
            }
        }
        throw new RuntimeException("Should not happen");
    }

    long part2(List<String> lines) {
        return countMinimalPattern(String.join("", lines));
    }

    static void main(String[] args) {
        new Day04().execute();
    }
}
