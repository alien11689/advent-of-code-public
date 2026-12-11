package dpr.aoc2026;

import dpr.commons.Day;
import dpr.commons.Util;

import java.util.ArrayList;
import java.util.Collection;
import java.util.LinkedList;
import java.util.List;
import java.util.Optional;
import java.util.Stack;

public class Day11 implements Day {
    @Override
    public int dayNum() {
        return 11;
    }

    @Override
    public void execute() {
        var lines = Util.getNotEmptyLinesFromFile(dayNum(), "input.txt");
        System.out.println(part1(lines));
        System.out.println(part2(lines));
    }

    long part1(List<String> lines) {
        var acc = 2026L;
        for (String line : lines) {
            String[] parts = line.split(" ");
            var left = parts[2];
            var operation = parts[3];
            var right = parts[4];
            if (parts.length > 5) {
                var comparision = parts[7];
                var compareValue = parts[8];
                if ("<".equals(comparision)) {
                    if (acc >= Long.parseLong(compareValue)) {
                        continue;
                    }
                } else {
                    if (acc <= Long.parseLong(compareValue)) {
                        continue;
                    }
                }
            }
            if ("+".equals(operation)) {
                acc += Long.parseLong(right);
            } else {
                acc = Long.parseLong(left) - acc;
            }
        }
        return acc;
    }

    record Range(long left, long right) implements Comparable<Range> {
        Range {
            if (left > right) {
                throw new RuntimeException(left + " lower than " + right);
            }
        }

        public static List<Range> consolidate(Collection<Range> newTarget) {
            var q = new LinkedList<>(newTarget.stream().sorted().toList());
            var result = new Stack<Range>();
            while (!q.isEmpty()) {
                var cur = q.poll();
                if (result.isEmpty()) {
                    result.push(cur);
                } else {
                    var prev = result.pop();
                    if (prev.right >= cur.left || prev.right + 1 == cur.left) {
                        result.push(prev.join(cur));
                    } else {
                        result.push(prev);
                        result.push(cur);
                    }
                }
            }
            return result;
        }

        private Range join(Range next) {
            return new Range(Long.min(left, next.left), Long.max(left, next.right));
        }

        long size() {
            return right - left + 1;
        }

        Range sub(long value) {
            long a = left - value;
            long b = right - value;
            return new Range(Long.min(a, b), Long.max(a, b));
        }

        Range subInv(long value) {
            long a = value - left;
            long b = value - right;
            return new Range(Long.min(a, b), Long.max(a, b));
        }

        @Override
        public int compareTo(Range o) {
            var leftCompare = Long.compare(left, o.left);
            if (leftCompare != 0) {
                return leftCompare;
            }
            return Long.compare(right, o.right);
        }

        public Optional<Range> getLowerThan(long compareValue) {
            if (left >= compareValue) {
                return Optional.empty();
            }
            if (right < compareValue) {
                return Optional.of(this);
            }
            return Optional.of(new Range(left, compareValue - 1));
        }

        public Optional<Range> getLowerOrEqualThan(long compareValue) {
            if (left > compareValue) {
                return Optional.empty();
            }
            if (right <= compareValue) {
                return Optional.of(this);
            }
            return Optional.of(new Range(left, compareValue));
        }

        public Optional<Range> getHigherOrEqualThen(long compareValue) {
            if (left >= compareValue) {
                return Optional.of(this);
            }
            if (right < compareValue) {
                return Optional.empty();
            }
            return Optional.of(new Range(compareValue, right));
        }

        public Optional<Range> getHigherThan(long compareValue) {
            if (left > compareValue) {
                return Optional.of(this);
            }
            if (right <= compareValue) {
                return Optional.empty();
            }
            return Optional.of(new Range(compareValue + 1, right));
        }
    }

    long part2(List<String> lines) {
        var target = List.of(new Range(2026L, 2026L));
        for (int i = lines.size() - 1; i >= 0; i--) {
            String line = lines.get(i);
            var newTarget = new ArrayList<Range>();
//            System.out.println(i + "/" + (lines.size() - 1) + ": " + line);
//            System.out.println(i + "/" + (lines.size() - 1) + ": " + target.size());
//            System.out.println(i + "/" + (lines.size() - 1) + ": " + target.stream().sorted().toList());
            String[] parts = line.split(" ");
            var left = parts[2];
            var operation = parts[3];
            var right = parts[4];
            for (Range acc : target) {
                // x = y + vvv
                // y = x - vvv

                // x = vvv - y
                // y = vvv - x
                var newValue = "+".equals(operation) ? acc.sub(Long.parseLong(right)) : acc.subInv(Long.parseLong(left));
                if (parts.length == 5) {
                    newTarget.add(newValue);
                } else {
                    // x if y < vvvv
                    // x if y > vvvv

                    var comparision = parts[7];
                    var compareValue = Long.parseLong(parts[8]);
                    if ("<".equals(comparision)) {
                        newValue.getLowerThan(compareValue).ifPresent(newTarget::add);
                        acc.getHigherOrEqualThen(compareValue).ifPresent(newTarget::add);
                    } else {
                        newValue.getHigherThan(compareValue).ifPresent(newTarget::add);
                        acc.getLowerOrEqualThan(compareValue).ifPresent(newTarget::add);
                    }
                }
            }
//            System.out.println(newTarget);
            target = Range.consolidate(newTarget);
        }
//        System.out.println(target.stream().sorted().toList());
        return target.stream().map(Range::size).reduce(0L, Long::sum);
    }

    static void main(String[] args) {
        new Day11().execute();
    }
}
