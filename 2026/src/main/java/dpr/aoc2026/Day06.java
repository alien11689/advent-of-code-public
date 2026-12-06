package dpr.aoc2026;

import dpr.commons.Day;
import dpr.commons.Pair;
import dpr.commons.Point2D;
import dpr.commons.Util;
import org.jetbrains.annotations.NotNull;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedList;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.stream.Collectors;

public class Day06 implements Day {

    @Override
    public int dayNum() {
        return 6;
    }

    @Override
    public void execute() {
        var lines = Util.getNotEmptyLinesFromFile(dayNum(), "input.txt");
        var points = new HashMap<String, Point2D>();
        points.put("1", new Point2D(47, 30));
        points.put("2", new Point2D(29, 59));
        points.put("3", new Point2D(56, 35));
        var solution1And2 = part1And2(lines, points, "2026");
        System.out.println(solution1And2.first());
        System.out.println(solution1And2.second());
    }

    Pair<String, String> part1And2(List<String> lines, Map<String, Point2D> points, String searched) {
        var destVectors = calculateVectors(points.get("1"), points.get("2"), points.get("3"));

        Pair<Set<String>, Set<Set<String>>> setSetPair = readConnections(lines);
        var ids = setSetPair.first();
        var connections = setSetPair.second();

        int side = (int) Math.sqrt(ids.size());
        var maxXY = side - 1;

        var adj = new HashMap<String, List<String>>();
        for (var c : connections) {
            var list = c.stream().toList();
            var a = list.getFirst();
            var b = list.get(1);
            var valueA = adj.getOrDefault(a, new ArrayList<>());
            valueA.add(b);
            adj.put(a, valueA);
            var valueB = adj.getOrDefault(b, new ArrayList<>());
            valueB.add(a);
            adj.put(b, valueB);
        }

//        System.out.println("Corners " + ids.stream().filter(id -> connections.stream().filter(c -> c.contains(id)).count() < 3).toList());
        var corner = ids.stream().filter(id -> connections.stream().filter(c -> c.contains(id)).count() < 3).findAny().orElseThrow();
        var positions = new HashMap<String, Point2D>();
        var queue = new LinkedList<String>();
        queue.add(corner);

        record State(String id, List<String> adj) implements Comparable<State> {
            @Override
            public int compareTo(@NotNull State o) {
                return adj.size() - o.adj.size();
            }
        }

        var visited = new HashSet<String>();
        visited.add(corner);
        var nextPoint = new Point2D(0, 0);

        var nextX = 0;
        var nextY = 1;

        while (!queue.isEmpty()) {
            String cur = queue.poll();
            positions.put(cur, nextPoint);
//            System.out.println("Setting "+ cur + " on "+ nextPoint);
            var newPoint = nextPoint.move(1, -1);
            if (newPoint.getY() < 0 || newPoint.getX() > maxXY) {
//                System.out.println("Breaking from " + nextPoint);
                if (nextY < maxXY) {
                    nextPoint = new Point2D(0, nextY++);
                } else {
                    nextPoint = new Point2D(nextX++, maxXY);
                }
            } else {
                nextPoint = newPoint;
            }
            var nextIds = adj.get(cur);
            List<State> nextStates = nextIds.stream().filter(id -> !visited.contains(id)).map(id -> {
                List<String> adj1 = adj.get(id);
//                adj1.removeAll(visited);
                return new State(id, adj1);
            }).sorted().toList();
            if (nextStates.size() > 2) {
                throw new RuntimeException("Error on " + nextStates);
            }
            for (State state : nextStates) {
                queue.add(state.id);
                visited.add(state.id);
            }
//            System.out.println("Queue size is " + queue.size() + ", visisted is " + visited.size() + ", positions size is " + positions.size());
        }
//        System.out.println(positions);
        String part1 = positions.entrySet().stream().filter(e -> e.getValue().equals(new Point2D(maxXY / 2, maxXY / 2))).findAny().orElseThrow().getKey();

        var options = new LinkedList<Map<String, Point2D>>();
        options.add(positions.entrySet().stream().map(e -> Map.entry(e.getKey(), mirrorHorizontal(e.getValue(), side))).collect(Collectors.toMap(e -> e.getKey(), e -> e.getValue())));
        options.add(positions.entrySet().stream().map(e -> Map.entry(e.getKey(), e.getValue())).collect(Collectors.toMap(e -> e.getKey(), e -> e.getValue())));

        var toCheck = new ArrayList<>(options);
        for (int i = 0; i < 6; ++i) {
            var option = options.poll();
            var newPos = option.entrySet().stream().map(e -> Map.entry(e.getKey(), rotateRight(e.getValue(), side))).collect(Collectors.toMap(e -> e.getKey(), e -> e.getValue()));
            toCheck.add(newPos);
            options.add(newPos);
        }

        for (Map<String, Point2D> curPoints : toCheck) {
            var vectors = calculateVectors(curPoints.get("1"), curPoints.get("2"), curPoints.get("3"));
            if (vectors.equals(destVectors)) {
                var light1 = curPoints.get("1");
                var target1 = points.get("1");
                var dx = target1.getX() - light1.getX();
                var dy = target1.getY() - light1.getY();
                var light2026 = curPoints.get(searched);
                var moved2026 = light2026.move(dx, dy);
                return new Pair<>(part1, moved2026.getX() + "," + moved2026.getY());
            }
        }

        throw new RuntimeException("No solution found");
    }

    private List<Point2D> calculateVectors(Point2D a, Point2D b, Point2D c) {
        return List.of(
                new Point2D(a.getX() - b.getX(), a.getY() - b.getY()),
                new Point2D(a.getX() - c.getX(), a.getY() - c.getY()),
                new Point2D(b.getX() - c.getX(), b.getY() - c.getY())
        );
    }

    private Point2D rotateRight(Point2D cur, int n) {
        return new Point2D(n - 1 - cur.getY(), cur.getX());
    }

    private Point2D mirrorHorizontal(Point2D cur, int n) {
        return new Point2D(n - 1 - cur.getX(), cur.getY());
    }

    private Pair<Set<String>, Set<Set<String>>> readConnections(List<String> lines) {
        var connections = new HashSet<Set<String>>();
        var ids = new HashSet<String>();
        lines.forEach(line -> {
            String[] split = line.split("-");
            var from = split[0];
            ids.add(from);
            for (var to : split[1].split(",")) {
                ids.add(to);
                var connection = new HashSet<String>();
                connection.add(from);
                connection.add(to);
                connections.add(connection);
            }
        });
        return new Pair<>(ids, connections);
    }

    static void main(String[] args) {
        new Day06().execute();
    }
}
