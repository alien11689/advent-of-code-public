package dpr.aoc2026;

import dpr.commons.Day;
import dpr.commons.Point2D;
import dpr.commons.Util;
import org.jetbrains.annotations.NotNull;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.PriorityQueue;
import java.util.Set;

public class Day10 implements Day {
    @Override
    public int dayNum() {
        return 10;
    }

    @Override
    public void execute() {
        var lines = Util.getLinesFromFile(dayNum(), "input.txt");
        System.out.println(part1(lines));
        System.out.println(part2(lines));
    }

    static class Labyrinth {
        private final List<Point2D> starts;
        private final List<Point2D> targets;
        private final Set<Point2D> map;

        Labyrinth(List<Point2D> starts, List<Point2D> targets, Set<Point2D> map) {
            this.starts = starts;
            this.targets = targets;
            this.map = map;
        }

        record State1(int length, Point2D cur) implements Comparable<State1> {
            @Override
            public int compareTo(@NotNull State1 o) {
                return Integer.compare(length, o.length);
            }
        }

        long solvePart1() {
            var sum = 0L;
            for (int i = 0; i < starts.size(); i++) {
//                System.out.println("Checking labyrinth " + i);
                var start = starts.get(i);
                var target = targets.get(i);
                var visited = new HashMap<Point2D, Integer>();
                var pq = new PriorityQueue<State1>();
                pq.offer(new State1(0, start));
                while (!pq.isEmpty()) {
//                    System.out.println("Pq size = " + pq.size());
                    var state = pq.poll();
                    if (visited.getOrDefault(state.cur, Integer.MAX_VALUE) <= state.length) {
                        continue;
                    }
                    visited.put(state.cur, state.length);
                    if (state.cur.equals(target)) {
                        sum += state.length;
                        break;
                    }
                    var newLength = state.length + 1;
                    state.cur.neighboursCross().stream().filter(map::contains).forEach(next -> {
//                        System.out.println("Checking neighbour " + next);
                        if (visited.getOrDefault(next, Integer.MAX_VALUE) >= newLength) {
                            pq.offer(new State1(newLength, next));
                        }
                    });
                }
            }
            return sum;
        }
    }

    long part1(List<String> lines) {
        var labyrinths = new ArrayList<Labyrinth>();
        var y = 0;
        var starts = new ArrayList<Point2D>();
        var targets = new ArrayList<Point2D>();
        var map = new HashSet<Point2D>();
        for (String line : lines) {
            for (int x = 0; x < line.length(); x++) {
                if (line.charAt(x) == '#') {
                    continue;
                }
                var cur = new Point2D(x, y);
                map.add(cur);
                if (line.charAt(x) == '@') {
                    starts.add(cur);
                }
                if (line.charAt(x) == 'S') {
                    targets.add(cur);
                }
            }
            ++y;
            if (line.isBlank()) {
                labyrinths.add(new Labyrinth(starts, targets, map));
                // new labyrinth
                y = 0;
                starts = new ArrayList<>();
                targets = new ArrayList<>();
                map = new HashSet<>();
            }
        }

        return labyrinths.stream().map(Labyrinth::solvePart1).reduce(1L, (a, b) -> a * b);
    }

    long part2(List<String> lines) {
        return 0;
    }

    static void main(String[] args) {
        new Day10().execute();
    }
}
