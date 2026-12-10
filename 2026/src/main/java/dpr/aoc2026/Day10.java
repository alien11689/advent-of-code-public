package dpr.aoc2026;

import dpr.commons.Day;
import dpr.commons.Point2D;
import dpr.commons.Util;
import org.jetbrains.annotations.NotNull;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.PriorityQueue;
import java.util.Set;
import java.util.function.Function;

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

        record State2(List<Point2D> cur, int length, int distance) implements Comparable<State2> {
            @Override
            public int compareTo(@NotNull State2 o) {
                return Integer.compare(length + distance, o.length + o.distance);
            }
        }

        long solvePart2() {
            var sum = 0L;
            var bfsHeuristic = new HashMap<Integer, Map<Point2D, Integer>>();
            for (int i = 0; i < starts.size(); i++) {
//                System.out.println("Checking labyrinth " + i);
                var target = targets.get(i);
                var visited = new HashMap<Point2D, Integer>();
                var pq = new PriorityQueue<State1>();
                pq.offer(new State1(0, target));
                while (!pq.isEmpty()) {
//                    System.out.println("Pq size = " + pq.size());
                    var state = pq.poll();
                    if (visited.getOrDefault(state.cur, Integer.MAX_VALUE) <= state.length) {
                        continue;
                    }
                    visited.put(state.cur, state.length);
                    var newLength = state.length + 1;
                    state.cur.neighboursCross().stream().filter(map::contains).forEach(next -> {
//                        System.out.println("Checking neighbour " + next);
                        if (visited.getOrDefault(next, Integer.MAX_VALUE) >= newLength) {
                            pq.offer(new State1(newLength, next));
                        }
                    });
                }
                bfsHeuristic.put(i, visited);
//                System.out.println("Heuristic calculated for " + i + " has items: " + visited.size());
            }

            var vector = new ArrayList<>(starts);
            var pq = new PriorityQueue<State2>();
            pq.offer(new State2(vector, 0, heuristic(vector, bfsHeuristic)));
            var dirs = new ArrayList<Function<Point2D, Point2D>>();
            dirs.add(p -> p.up(1));
            dirs.add(p -> p.down(1));
            dirs.add(p -> p.left(1));
            dirs.add(p -> p.right(1));
            var visited = new HashMap<List<Point2D>, Integer>();
            outer:
            while (!pq.isEmpty()) {
                var state = pq.poll();
                if (visited.getOrDefault(state.cur, Integer.MAX_VALUE) <= state.length) {
                    continue;
                }
                visited.put(state.cur, state.length);
                var newLength = state.length + 1;
                for (var action : dirs) {
                    var newVector = state.cur.stream().map(p -> {
                        var next = action.apply(p);
                        if (map.contains(next)) {
                            return next;
                        } else {
                            return p;
                        }
                    }).toList();
                    if (newVector.equals(targets)) {
//                        System.out.println("solved with " + newLength);
                        sum += newLength;
                        break outer;
                    }
                    if (visited.getOrDefault(newVector, Integer.MAX_VALUE) >= newLength) {
                        pq.offer(new State2(newVector, newLength, heuristic(newVector, bfsHeuristic)));
                    }
                }
            }
            return sum;
        }

        private int heuristic(List<Point2D> vector, HashMap<Integer, Map<Point2D, Integer>> bfsHeuristic) {
            var value = Integer.MIN_VALUE;
            for (int i = 0; i < vector.size(); i++) {
                var p = vector.get(i);
                var v = bfsHeuristic.get(i).get(p);
                if (v > value) {
                    value = v;
                }
            }
            return value;
        }
    }

    long part1(List<String> lines) {
        var labyrinths = parseInput(lines);

        return labyrinths.stream().map(Labyrinth::solvePart1).reduce(1L, (a, b) -> a * b);
    }

    private static ArrayList<Labyrinth> parseInput(List<String> lines) {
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
        return labyrinths;
    }

    long part2(List<String> lines) {
        var labyrinths = parseInput(lines);

        return labyrinths.stream().map(Labyrinth::solvePart2).reduce(1L, (a, b) -> a * b);
    }

    static void main(String[] args) {
        new Day10().execute();
    }
}
