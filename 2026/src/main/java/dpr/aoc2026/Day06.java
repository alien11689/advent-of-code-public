package dpr.aoc2026;

import dpr.commons.Day;
import dpr.commons.Point2D;
import dpr.commons.Util;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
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
        System.out.println(part1(lines));
        System.out.println(part2(lines));
    }

    long part1(List<String> lines) {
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
        while (connections.size() > 1) {
            var idsToDrop = new HashSet<String>();
            var connectionsToDrop = new HashSet<Set<String>>();
            for (var id : ids) {
                List<Set<String>> cons = connections.stream().filter(c -> c.contains(id)).toList();
                if (cons.size() < 4) {
                    idsToDrop.add(id);
                    connectionsToDrop.addAll(cons);
                }
            }
            ids.removeAll(idsToDrop);
            connections.removeAll(connectionsToDrop);
        }
        return ids.stream().findAny().map(Long::parseLong).orElseThrow();
    }

    String part2(List<String> lines) {
        var points = new HashMap<String, Point2D>();
        points.put("1", new Point2D(47, 30));
        points.put("2", new Point2D(29, 59));
        points.put("3", new Point2D(56, 35));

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
        // drop all ids that are outside the square containing 2026 or known points
        var dropped = new HashSet<String>();
        outer:
        while (true) {
            var idsToDrop = new HashSet<String>();
            var side = (int) Math.sqrt(ids.size());
//            System.out.println("Ids: " + ids.size() + ", side: " + side);
            for (var id : ids) {
                List<Set<String>> cons = connections.stream().filter(c -> c.contains(id)).toList();
                if (cons.size() < 4) {
                    idsToDrop.add(id);
                }
            }
            if (idsToDrop.contains("2026")) {
//                System.out.println("2026 is on edge, stopping");
                break;
            }
            if (points.keySet().stream().anyMatch(idsToDrop::contains)) {
                var pointsOnEdges = points.entrySet().stream().filter(e -> idsToDrop.contains(e.getKey())).toList();
//                System.out.println("Points on edges: " + pointsOnEdges);
                var minX = points.values().stream().map(Point2D::getX).min(Integer::compareTo).orElseThrow();
                var maxX = points.values().stream().map(Point2D::getX).max(Integer::compareTo).orElseThrow();
                var minY = points.values().stream().map(Point2D::getY).min(Integer::compareTo).orElseThrow();
                var maxY = points.values().stream().map(Point2D::getY).max(Integer::compareTo).orElseThrow();
                int dx = maxX - minX;
                var dy = maxY - minY;
//                System.out.println("Square: minX=" + minX + ", maxX=" + maxX + ", minY=" + minY + ", maxY=" + maxY + ", dx=" + dx + ", dy=" + dy);
                for (var pointOnEdge : pointsOnEdges) {
                    var id = pointOnEdge.getKey();
                    var point = pointOnEdge.getValue();
                    var adjPoints = connections.stream().filter(c -> c.contains(id)).flatMap(Set::stream).collect(Collectors.toSet());
//                    System.out.println("Point on edge: " + pointOnEdge + ", adj ids: " + adjPoints);
                    Set<String> otherIds = adjPoints.stream().filter(ap -> !idsToDrop.contains(ap)).collect(Collectors.toSet());
                    if (otherIds.isEmpty()) {
                        // corner
                        adjPoints.removeIf(oi -> oi.equals(id));
                        var nexts = new ArrayList<Set<String>>();
                        adjPoints.forEach(ap -> {
                            var nextAdj = connections.stream().filter(c -> c.contains(ap))
                                    .flatMap(Set::stream)
                                    .filter(i -> !i.equals(ap) && !i.equals(id))
                                    .collect(Collectors.toSet());
                            nexts.add(nextAdj);
                        });
                        nexts.get(0).retainAll(nexts.get(1));
                        otherIds = nexts.get(0);
                    }
                    if (otherIds.size() != 1) {
                        throw new RuntimeException("Expected exactly one other id for point on edge: " + pointOnEdge + " but found: " + otherIds);
                    }
                    var otherId = otherIds.stream().findAny().orElseThrow();
                    if (dropped.contains(otherId)) {
                        throw new RuntimeException("Other id " + otherId + " has already been dropped");
                    }
                    if (point.getX() == minX) {
                        if (point.getY() == minY || point.getY() == maxY) {
                            if (dx == dy) {
                                var newPoint = new Point2D(point.getX() + 1, point.getY() == minY ? point.getY() + 1 : point.getY() - 1);
//                                System.out.println("Adding point for " + otherId + ": " + newPoint);
                                points.put(otherId, newPoint);
                            } else if (dx < dy) {
                                var newPoint = new Point2D(point.getX(), point.getY() == minY ? point.getY() + 1 : point.getY() - 1);
//                                System.out.println("Adding point for " + otherId + ": " + newPoint);
                                points.put(otherId, newPoint);
                            } else {
                                throw new RuntimeException("Do not know what to do");
                            }
                        } else {
                            var newPoint = new Point2D(point.getX() + 1, point.getY());
//                            System.out.println("Adding point for " + otherId + ": " + newPoint);
                            points.put(otherId, newPoint);
                        }
                    } else if (point.getX() == maxX) {
                        if (point.getY() == minY || point.getY() == maxY) {
                            if (dx == dy) {
                                var newPoint = new Point2D(point.getX() - 1, point.getY() == minY ? point.getY() + 1 : point.getY() - 1);
//                                System.out.println("Adding point for " + otherId + ": " + newPoint);
                                points.put(otherId, newPoint);
                            } else {
                                throw new RuntimeException("Do not know what to do");
                            }
                        } else {
                            var newPoint = new Point2D(point.getX() - 1, point.getY());
//                            System.out.println("Adding point for " + otherId + ": " + newPoint);
                            points.put(otherId, newPoint);
                        }
                    } else if (point.getY() == minY) {
                        if (point.getX() == minX || point.getX() == maxX) {
                            break outer;
//                            System.out.println(pointOnEdge + " is on corner with adjacent id " + otherId + ", all adj: " + adjPoints);
//                            var newPoint = new Point2D(point.getX() == minX ? point.getX() + 1 : point.getX() - 1, point.getY() + 1);
//                            System.out.println("Adding point for " + otherId + ": " + newPoint);
//                            points.put(otherId, newPoint);
                        } else {
                            var newPoint = new Point2D(point.getX(), point.getY() + 1);
//                            System.out.println("Adding point for " + otherId + ": " + newPoint);
                            points.put(otherId, newPoint);
                        }
                    } else if (point.getY() == maxY) {
                        if (point.getX() == minX || point.getX() == maxX) {
                            break outer;
//                            System.out.println(pointOnEdge + " is on corner with adjacent id " + otherId + ", all adj: " + adjPoints);
//                            var newPoint = new Point2D(point.getX() == minX ? point.getX() + 1 : point.getX() - 1, point.getY() - 1);
//                            System.out.println("Adding point for " + otherId + ": " + newPoint);
//                            points.put(otherId, newPoint);
                        } else {
                            var newPoint = new Point2D(point.getX(), point.getY() - 1);
//                            System.out.println("Adding point for " + otherId + ": " + newPoint);
                            points.put(otherId, newPoint);
                        }
                    } else {
//                        System.out.println("Point " + pointOnEdge + " is not on edge of square: minX=" + minX + ", maxX=" + maxX + ", minY=" + minY + ", maxY=" + maxY);
                        throw new RuntimeException("Point is not on edge: " + pointOnEdge);
                    }
//                    System.out.println("Other id " + otherId + " is in ids: " + ids.contains(otherId));
//                    System.out.println("Other id " + otherId + " is in points: " + points.containsKey(otherId));
//                    System.out.println("Other id " + otherId + " is not in idsToDrop: " + !idsToDrop.contains(otherId));

                }
            }
            ids.removeAll(idsToDrop);
            dropped.addAll(idsToDrop);
//            System.out.println("Dropping " + idsToDrop);
            for (var id : idsToDrop) {
                connections.removeIf(c -> c.contains(id));
            }
            idsToDrop.forEach(points::remove);
//            System.out.println("Ids after drop: " + ids.size());
        }
//        System.out.println(points);
//        System.out.println(connections);
//        points.forEach((id, point) -> {
//            connections.stream().filter(c -> c.contains(id)).forEach(c -> {
//                System.out.println("Connection: " + c + " at " + point);
//            });
//        });
        // assumption
        // {476=Point2D(x=32, y=54), 1533=Point2D(x=48, y=38), 75=Point2D(x=47, y=38)}
        // 2026 is on edge
        {
            var edges = ids.stream().filter(id -> connections.stream().filter(c -> c.contains(id)).count() < 4).collect(Collectors.toSet());
//            System.out.println("Edges: " + edges);
            var curId = "75";
            var cur = points.get(curId);
            var dx = -1;
            var dy = 0;
            var visited = new HashSet<String>();
            visited.add("1533");
            while (true) {
                visited.add(curId);
                var finalCurId = curId;
                var cons = connections.stream().filter(c -> c.contains(finalCurId)).flatMap(Set::stream)
                        .filter(id -> !visited.contains(id)).collect(Collectors.toSet());
                if (cons.size() == 1) {
                    // turn left
                    if (dx == -1) {
                        dx = 0;
                        dy = 1;
                    } else if (dy == 1) {
                        dx = 1;
                        dy = 0;
                    } else if (dx == 1) {
                        dx = 0;
                        dy = -1;
                    } else if (dy == -1) {
                        dx = -1;
                        dy = 0;
                    } else {
                        break;
                    }
                }
                // go
                var nextPoint = new Point2D(cur.getX() + dx, cur.getY() + dy);
                var nextId = cons.stream().filter(edges::contains).findAny().orElseThrow();
                if (nextId.equals("2026")) {
                    return nextPoint.getX() + "," + nextPoint.getY();
                }
                curId = nextId;
                cur = nextPoint;
            }
        }
        throw new RuntimeException("Could not find 2026");
    }

    static void main(String[] args) {
        new Day06().execute();
    }
}
