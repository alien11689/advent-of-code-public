package dpr.aoc2026;

import dpr.commons.Day;
import dpr.commons.Point2D;
import dpr.commons.Util;
import org.jetbrains.annotations.NotNull;

import java.util.ArrayDeque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.PriorityQueue;
import java.util.stream.Collectors;

public class Day09 implements Day {
    @Override
    public int dayNum() {
        return 9;
    }

    @Override
    public void execute() {
        var lines = Util.getNotEmptyLinesFromFile(dayNum(), "input.txt");
        System.out.println(part1(lines));
        System.out.println(part2(lines));
    }

    long part1(List<String> lines) {
        var m = parseMap(lines);

        iterateModifying(m);

        return calculateResult(m);
    }

    private void iterateModifying(HashMap<Point2D, Character> m) {
        while (true) {
            var updated = false;
            for (var cur : m.entrySet().stream().filter(e -> e.getValue().equals('.')).map(e -> e.getKey()).toList()) {
                var value = m.get(cur);
                if (value != '.') {
                    continue;
                }
                var up = forUp(m.getOrDefault(cur.up(1), '#'));
                var down = forDown(m.getOrDefault(cur.down(1), '#'));
                var left = forLeft(m.getOrDefault(cur.left(1), '#'));
                var right = forRight(m.getOrDefault(cur.right(1), '#'));

                var newValue = detect(up, down, left, right);
                if (newValue != null) {
                    updated = true;
                    m.put(cur, newValue);
                }
            }
            if (!updated) {
                break;
            }
        }
    }

    private Long calculateResult(Map<Point2D, Character> m) {
        return m.entrySet().stream()
                .map(e -> (1L + 1000L * e.getKey().getX() + e.getKey().getY()) * valueOf(e.getValue()))
                .reduce(0L, Long::sum);
    }

    private static HashMap<Point2D, Character> parseMap(List<String> lines) {
        var m = new HashMap<Point2D, Character>();
        for (int y = 0; y < lines.size(); y++) {
            var line = lines.get(y);
            for (int x = 0; x < line.length(); x++) {
                m.put(new Point2D(x, y), line.charAt(x));
            }
        }
        return m;
    }

    private Character detect(Type up, Type down, Type left, Type right) {
        if (up == Type.OPEN && down == Type.OPEN) {
            return '|';
        }
        if (up == Type.CLOSED && down == Type.CLOSED) {
            return '-';
        }
        if (left == Type.OPEN && right == Type.OPEN) {
            return '-';
        }
        if (left == Type.CLOSED && right == Type.CLOSED) {
            return '|';
        }
        if (up == Type.CLOSED && left == Type.CLOSED) {
            return 'F';
        }
        if (up == Type.OPEN && left == Type.OPEN) {
            return 'J';
        }
        if (up == Type.CLOSED && right == Type.CLOSED) {
            return '7';
        }
        if (up == Type.OPEN && right == Type.OPEN) {
            return 'L';
        }
        if (down == Type.CLOSED && left == Type.CLOSED) {
            return 'L';
        }
        if (down == Type.OPEN && left == Type.OPEN) {
            return '7';
        }
        if (down == Type.CLOSED && right == Type.CLOSED) {
            return 'J';
        }
        if (down == Type.OPEN && right == Type.OPEN) {
            return 'F';
        }
        return null;
    }

    private Type forUp(char c) {
        return switch (c) {
            case '#', '-', 'L', 'J' -> Type.CLOSED;
            case '|', '7', 'F' -> Type.OPEN;
            default -> Type.UNKNOWN;
        };
    }

    private Type forDown(char c) {
        return switch (c) {
            case '#', '-', '7', 'F' -> Type.CLOSED;
            case '|', 'L', 'J' -> Type.OPEN;
            default -> Type.UNKNOWN;
        };
    }

    private Type forLeft(char c) {
        return switch (c) {
            case '#', '|', '7', 'J' -> Type.CLOSED;
            case '-', 'L', 'F' -> Type.OPEN;
            default -> Type.UNKNOWN;
        };
    }

    private Type forRight(char c) {
        return switch (c) {
            case '#', '|', 'L', 'F' -> Type.CLOSED;
            case '-', '7', 'J' -> Type.OPEN;
            default -> Type.UNKNOWN;
        };
    }

    enum Type {
        OPEN,
        CLOSED,
        UNKNOWN
    }

    private long valueOf(char value) {
        return switch (value) {
            case '|' -> 2;
            case '-' -> 3;
            case 'F' -> 5;
            case '7' -> 7;
            case 'L' -> 11;
            case 'J' -> 13;
            case '.', '#' -> 0;
            default -> throw new RuntimeException("Unknown char " + value);
        };
    }

    record State(Map<Point2D, Character> map, long empty, Move move) implements Comparable<State> {
        @Override
        public int compareTo(@NotNull State o) {
            return Long.compare(empty, o.empty);
        }
    }

    long part2(List<String> lines) {
        var m = parseMap(lines);

        iterateModifying(m);
//        System.out.println("Empty: " + countEmpty(m));

        var q = new PriorityQueue<State>();
        q.offer(new State(m, countEmpty(m), null));

        while (!q.isEmpty()) {
//            System.out.println("Q size is " + q.size());
            var state = q.poll();
            var nextEmpty = driveToNextEmpty(state.map, state.move);
            if (nextEmpty.isEmpty()) {
                continue; // dead end
            }
            var move = nextEmpty.get();
            var possibleNow = findPossible(state.map, move.to);
            for (var c : possibleNow) {
                var newMap = new HashMap<>(state.map);
                newMap.put(move.to, c);
                iterateModifying(newMap);
                long empty = countEmpty(newMap);
                if (empty > 0) {
                    if (allEmptyReachable(newMap)) {
                        q.offer(new State(newMap, empty, move));
                    }
                } else {
                    if (oneCircuit(newMap)) {
//                        print(newMap);
                        return calculateResult(newMap);
                    }
                }
            }
        }
        if (countEmpty(m) == 0) {
            return calculateResult(m);
        }

        throw new RuntimeException("Not solved");
    }

    private List<Character> findPossible(Map<Point2D, Character> m, Point2D cur) {
        var up = forUp(m.getOrDefault(cur.up(1), '#'));
        var down = forDown(m.getOrDefault(cur.down(1), '#'));
        var left = forLeft(m.getOrDefault(cur.left(1), '#'));
        var right = forRight(m.getOrDefault(cur.right(1), '#'));

        if (up == Type.OPEN && left == Type.UNKNOWN && right == Type.UNKNOWN && down == Type.UNKNOWN) {
            return List.of('|', 'L', 'J');
        }
        if (up == Type.OPEN && left == Type.UNKNOWN && right == Type.UNKNOWN && down == Type.CLOSED) {
            return List.of('L', 'J');
        }
        if (up == Type.CLOSED && left == Type.UNKNOWN && right == Type.OPEN && down == Type.UNKNOWN) {
            return List.of('-', 'F');
        }
        if (up == Type.CLOSED && left == Type.OPEN && right == Type.UNKNOWN && down == Type.UNKNOWN) {
            return List.of('-', '7');
        }
        if (up == Type.OPEN && left == Type.UNKNOWN && right == Type.CLOSED && down == Type.UNKNOWN) {
            return List.of('|', 'J');
        }
        if (up == Type.OPEN && left == Type.CLOSED && right == Type.UNKNOWN && down == Type.UNKNOWN) {
            return List.of('|', 'L');
        }
        if (up == Type.UNKNOWN && left == Type.OPEN && right == Type.UNKNOWN && down == Type.UNKNOWN) {
            return List.of('-', '7', 'J');
        }
        if (up == Type.UNKNOWN && left == Type.OPEN && right == Type.UNKNOWN && down == Type.CLOSED) {
            return List.of('-', 'J');
        }
        if (up == Type.UNKNOWN && left == Type.UNKNOWN && right == Type.OPEN && down == Type.CLOSED) {
            return List.of('-', 'L');
        }
        if (up == Type.UNKNOWN && left == Type.CLOSED && right == Type.UNKNOWN && down == Type.OPEN) {
            return List.of('|', 'F');
        }
        if (up == Type.UNKNOWN && left == Type.UNKNOWN && right == Type.CLOSED && down == Type.OPEN) {
            return List.of('|', '7');
        }
        if (up == Type.CLOSED && left == Type.UNKNOWN && right == Type.UNKNOWN && down == Type.OPEN) {
            return List.of('F', '7');
        }
        if (up == Type.UNKNOWN && left == Type.UNKNOWN && right == Type.UNKNOWN && down == Type.OPEN) {
            return List.of('|', 'F', '7');
        }
        if (up == Type.UNKNOWN && left == Type.UNKNOWN && right == Type.OPEN && down == Type.UNKNOWN) {
            return List.of('-', 'L', 'F');
        }
        if (up == Type.UNKNOWN && left == Type.CLOSED && right == Type.OPEN && down == Type.UNKNOWN) {
            return List.of('F', 'L');
        }
        if (up == Type.UNKNOWN && left == Type.OPEN && right == Type.CLOSED && down == Type.UNKNOWN) {
            return List.of('J', '7');
        }
        throw new RuntimeException("Missing possible for up = " + up + ", left = " + left + ", right = " + right + ", down = " + down);
    }

    record Move(Point2D from, Point2D to) {
    }

    private Optional<Move> driveToNextEmpty(Map<Point2D, Character> map, Move move) {
        // we can find first not # and not # but it's always F
        var cur = move == null ? new Point2D(0, 0) : move.to;
        var visited = new HashSet<Point2D>();
        if (move != null){
            visited.add(move.from);
        }
        while (true) {
            visited.add(cur);
            var next = nexts(cur, map.get(cur)).stream().filter(p -> !visited.contains(p)).toList().stream().findFirst();
            if (next.isEmpty()) {
                return Optional.empty();
            }
            if (map.get(next.get()) == '.') {
                var finalCur = cur;
                return next.map(n -> new Move(finalCur, n));
            } else {
                cur = next.get();
            }
        }
    }

//    private void print(Map<Point2D, Character> m) {
//        var maxPoint = m.keySet().stream().max(Point2D::compareTo).orElseThrow();
//        for (int y = 0; y <= maxPoint.getY(); y++) {
//            for (int x = 0; x <= maxPoint.getX(); x++) {
//                System.out.print(m.get(new Point2D(x, y)));
//            }
//            System.out.println();
//        }
//    }

    private long countEmpty(Map<Point2D, Character> m) {
        return m.values().stream().filter(c -> c == '.').count();
    }

    private boolean oneCircuit(Map<Point2D, Character> m) {
        var toVisit = m.entrySet().stream().filter(e -> e.getValue() != '#').map(e -> e.getKey()).collect(Collectors.toSet());
        var cur = new Point2D(0, 0);
        var visited = new HashSet<Point2D>();
        while (true) {
            visited.add(cur);
            var possibleNexts = nexts(cur, m.get(cur)).stream().filter(p -> !visited.contains(p)).toList();
            if (possibleNexts.isEmpty()) {
                return visited.equals(toVisit);
            }
            cur = possibleNexts.getFirst();
        }
    }

    private List<Point2D> nexts(Point2D cur, char value) {
        return switch (value) {
            case 'L' -> List.of(cur.right(1), cur.up(1));
            case 'J' -> List.of(cur.left(1), cur.up(1));
            case 'F' -> List.of(cur.right(1), cur.down(1));
            case '7' -> List.of(cur.left(1), cur.down(1));
            case '-' -> List.of(cur.left(1), cur.right(1));
            case '|' -> List.of(cur.up(1), cur.down(1));
            default -> throw new RuntimeException("Unknown next");
        };
    }

    private boolean allEmptyReachable(Map<Point2D, Character> map) {
        var start = new Point2D(0, 0);

        var visited = new HashSet<Point2D>();
        var queue = new ArrayDeque<Point2D>();

        queue.add(start);
        visited.add(start);

        while (!queue.isEmpty()) {
            var cur = queue.poll();
            var value = map.get(cur);

            var candidates = value == '.' ? List.of(
                    cur.up(1),
                    cur.down(1),
                    cur.left(1),
                    cur.right(1)
            ) : nexts(cur, value);

            for (var next : candidates) {
                if (visited.contains(next)) {
                    continue;
                }

                var nextValue = map.get(next);

                if (nextValue == null || nextValue == '#') {
                    continue;
                }

                if (nextValue != '.' && !nexts(next, nextValue).contains(cur)) {
                    continue;
                }

                visited.add(next);
                queue.add(next);
            }
        }

        return map.entrySet().stream()
                .filter(e -> e.getValue() != '#')
                .allMatch(e -> visited.contains(e.getKey()));
    }

    static void main(String[] args) {
        new Day09().execute();
    }
}
