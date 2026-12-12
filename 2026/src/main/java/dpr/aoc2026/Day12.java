package dpr.aoc2026;

import dpr.commons.Day;
import dpr.commons.Dir;
import dpr.commons.Pair;
import dpr.commons.Point2D;
import dpr.commons.Util;

import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.PriorityQueue;
import java.util.Set;

public class Day12 implements Day {
    @Override
    public int dayNum() {
        return 12;
    }

    @Override
    public void execute() {
        var lines = Util.getLinesFromFile(dayNum(), "input.txt");
        System.out.println(part1(lines, 9)); // top level + 8 nested + base paths
    }

    long part1(List<String> lines, int maxLevel) {
        var rooms = parseRooms(lines);
//        rooms.values().forEach(System.out::println);
        var paths = new HashMap<Pair<Character, Integer>, Map<Set<Dir>, Long>>();
        rooms.values().forEach(room -> {
            paths.put(new Pair<>(room.name, 0), room.paths);
        });
        for (int level = 1; level <= maxLevel; ++level) {
            int finalLevel = level;
            rooms.values().forEach(room -> {
                paths.put(new Pair<>(room.name, finalLevel), room.buildPaths(paths, finalLevel - 1, room.mapRecursive.length));
            });
        }
//        System.out.println(paths.get(new Pair<>('T', maxLevel)));
        return paths.get(new Pair<>('T', maxLevel)).get(Set.of(Dir.W, Dir.E));
    }

    record Room(char name, char[][] mapRecursive, Map<Set<Dir>, Long> paths) {
        public Map<Set<Dir>, Long> buildPaths(Map<Pair<Character, Integer>, Map<Set<Dir>, Long>> paths, int levelToUse, int length) {
            var result = new HashMap<Set<Dir>, Long>();
            var starts = Map.of(
                    new Point2D(0, length / 2), Dir.W,
                    new Point2D(length / 2, 0), Dir.N,
                    new Point2D(length / 2, length - 1), Dir.S,
                    new Point2D(length - 1, length / 2), Dir.E
            );
            record State(long length, Point2D cur, Dir enter) implements Comparable<State> {
                @Override
                public int compareTo(State o) {
                    return Long.compare(length, o.length);
                }
            }

            for (var start : starts.entrySet()) {
                var target = start.getKey();
                var visited = new HashMap<Pair<Point2D, Dir>, Long>();
                var pq = new PriorityQueue<State>();
                pq.offer(new State(0, target, start.getValue()));
                while (!pq.isEmpty()) {
                    var state = pq.poll();
                    Pair<Point2D, Dir> cacheKey = new Pair<>(state.cur, state.enter);
                    if (visited.getOrDefault(cacheKey, Long.MAX_VALUE) <= state.length) {
                        continue;
                    }
                    visited.put(cacheKey, state.length);
                    var curPoint = state.cur;
                    var curRoom = mapRecursive[curPoint.getY()][curPoint.getX()];
                    Map<Set<Dir>, Long> passages = paths.get(new Pair<>(curRoom, levelToUse));
                    passages.entrySet().forEach(passage -> {
                        if (passage.getKey().contains(state.enter)) {
                            Dir nextDir = passage.getKey().stream().filter(s -> s != state.enter).findFirst().get();
                            Point2D newPoint = curPoint.move(nextDir, 1);
                            if (!(newPoint.getX() < 0 || newPoint.getY() < 0 || newPoint.getX() >= length || newPoint.getY() >= length)) {
                                pq.offer(new State(state.length + passage.getValue() + 1, newPoint, nextDir.opposite()));
                            }
                        }
                    });
                }
                for (var end : starts.entrySet()) {
                    if (start.getKey().equals(end.getKey())) {
                        continue;
                    }

                    var endRoom = mapRecursive[end.getKey().getY()][end.getKey().getX()];
                    var endPaths = paths.get(new Pair<>(endRoom, levelToUse));

                    for (var enter : starts.values()) {
                        if (enter == end.getValue()) {
                            continue;
                        }

                        var finalCost = endPaths.get(Set.of(enter, end.getValue()));
                        if (finalCost == null) {
                            continue;
                        }

                        var steps = visited.get(new Pair<>(end.getKey(), enter));
                        if (steps != null) {
                            result.merge(
                                    Set.of(start.getValue(), end.getValue()),
                                    steps + finalCost,
                                    Math::min
                            );
                        }
                    }
                }
            }
            return result;
        }
    }

    private Map<Character, Room> parseRooms(List<String> lines) {
        var rooms = new HashMap<Character, Room>();
        var i = 0;
        while (i < lines.size()) {
            if (lines.get(i).isEmpty()) {
                ++i;
                continue;
            }
            var currentRoom = lines.get(i).split("\"")[1].charAt(0);
            i += 2;
            int length = lines.get(i).length();
            char[][] mapRecusvive = new char[length][];
            for (int y = 0; y < length; ++y) {
                mapRecusvive[y] = lines.get(i + y).toCharArray();
            }
            i += length + 1;
            Set<Point2D> available = new HashSet<>();
            for (int y = 0; y < length; ++y) {
                var line = lines.get(i + y);
                for (int x = 0; x < length; ++x) {
                    if (line.charAt(x) == '.') {
                        available.add(new Point2D(x, y));
                    } else if (line.charAt(x) != '#') {
                        throw new RuntimeException("Wrong in parsing");
                    }
                }
            }
            rooms.put(currentRoom, new Room(currentRoom, mapRecusvive, calculatePaths(available, length)));
            i += length + 1;
        }
        return rooms;
    }

    private Map<Set<Dir>, Long> calculatePaths(Set<Point2D> available, int length) {
        var result = new HashMap<Set<Dir>, Long>();
        var starts = Map.of(
                new Point2D(0, length / 2), Dir.W,
                new Point2D(length / 2, 0), Dir.N,
                new Point2D(length / 2, length - 1), Dir.S,
                new Point2D(length - 1, length / 2), Dir.E
        );
        record State(Long length, Point2D cur) implements Comparable<State> {
            @Override
            public int compareTo(State o) {
                return Long.compare(length, o.length);
            }
        }

        for (var start : starts.entrySet()) {
            var target = start.getKey();
            var visited = new HashMap<Point2D, Long>();
            var pq = new PriorityQueue<State>();
            pq.offer(new State(0L, target));
            while (!pq.isEmpty()) {
                var state = pq.poll();
                if (visited.getOrDefault(state.cur, Long.MAX_VALUE) <= state.length) {
                    continue;
                }
                visited.put(state.cur, state.length);
                var newLength = state.length + 1;
                state.cur.neighboursCross().stream().filter(available::contains).forEach(next -> {
                    if (visited.getOrDefault(next, Long.MAX_VALUE) >= newLength) {
                        pq.offer(new State(newLength, next));
                    }
                });
            }
            for (var end : starts.entrySet()) {
                if (start.getKey().equals(end.getKey())) {
                    continue;
                }
                Long steps = visited.get(end.getKey());
                if (steps != null) {
                    result.put(Set.of(start.getValue(), end.getValue()), steps);
                }
            }
        }
        return result;
    }

    static void main(String[] args) {
        new Day12().execute();
    }
}
