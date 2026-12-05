package dpr.aoc2026;

import dpr.commons.Day;
import dpr.commons.Util;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.PriorityQueue;
import java.util.stream.Collectors;

public class Day05 implements Day {
    @Override
    public int dayNum() {
        return 5;
    }

    @Override
    public void execute() {
        var lines = Util.getNotEmptyLinesFromFile(dayNum(), "input.txt");
        System.out.println(part1(lines));
        System.out.println(part2(lines));
    }

    record State(long current, int steps) implements Comparable<State> {
        @Override
        public int compareTo(State o) {
            return Long.compare(steps, o.steps);
        }
    }

    interface Operation {
        long transform(long x);
    }

    long part1(List<String> lines) {
        var operations = parseOperations(lines.getFirst());
        var visited = new HashSet<Long>();
        var pq = new PriorityQueue<State>();
        pq.offer(new State(0, 0));
        while (!pq.isEmpty()) {
            var state = pq.poll();
            long current = state.current;
            var added = visited.add(current);
            if (!added || state.steps >= 3) {
                continue;
            }
            operations.stream()
                    .map(op -> op.transform(current))
                    .collect(Collectors.toSet()).forEach(newValue -> {
                        if (!visited.contains(newValue)) {
                            pq.offer(new State(newValue, state.steps + 1));
                        }
                    });
        }
        return visited.stream().reduce(0L, Long::sum);
    }

    private List<Operation> parseOperations(String line) {
        String[] split = line.split("(\\[|\\]| )+");
        var operation = new ArrayList<Operation>();
        for (String s : split) {
            if (s.isEmpty()) {
                continue;
            }
            if (s.startsWith("*")) {
                var value = Long.parseLong(s.substring(1));
                operation.add(x -> x * value);
            } else if (s.contains("->")) {
                String[] split1 = s.split("->");
                operation.add(x -> {
                    String s1 = String.valueOf(x);
                    return Long.parseLong(s1.replaceAll(split1[0], split1[1]));
                });
            } else if (s.startsWith("/")) {
                var value = Long.parseLong(s.substring(1));
                operation.add(new Operation() {
                    @Override
                    public long transform(long x) {
                        return x / value;
                    }
                });
            } else if (s.equals("oct")) {
                operation.add(x -> Long.parseLong(Long.toOctalString(x)));
            } else if (s.equals("bksp")) {
                operation.add(x -> x / 10);
            } else {
                operation.add(x -> x * 10 + Long.parseLong(s));
            }
        }

        return operation;
    }

    long part2(List<String> lines) {
        var operations = parseOperations(lines.getFirst());
        var visited = new HashSet<Long>();
        var pq = new PriorityQueue<State>();
        pq.offer(new State(0, 0));
        while (!pq.isEmpty()) {
            var state = pq.poll();
            long current = state.current;
            var added = visited.add(current);
            if (!added) {
                continue;
            }
            operations.stream()
                    .map(op -> op.transform(current))
                    .collect(Collectors.toSet()).forEach(newValue -> {
                        if (!visited.contains(newValue) && String.valueOf(newValue).length() <= 4) {
                            pq.offer(new State(newValue, state.steps + 1));
                        }
                    });
        }
        return visited.stream().reduce(0L, Long::sum);
    }

    static void main(String[] args) {
        new Day05().execute();
    }
}
