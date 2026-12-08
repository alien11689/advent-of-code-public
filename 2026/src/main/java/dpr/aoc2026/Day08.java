package dpr.aoc2026;

import dpr.commons.Day;
import dpr.commons.Util;

import java.util.HashMap;
import java.util.List;

public class Day08 implements Day {
    @Override
    public int dayNum() {
        return 8;
    }

    @Override
    public void execute() {
        var lines = Util.getNotEmptyLinesFromFile(dayNum(), "input.txt");
        System.out.println(part1(lines));
        System.out.println(part2(lines));
    }

    String part1(List<String> lines) {
        var seed = lines.get(0).split(": ")[1];
        var passwordStart = Integer.parseInt(lines.get(1).split(": ")[1]);
        var passwordLength = Integer.parseInt(lines.get(2).split(": ")[1]);
        int n = 1;
        var sb = new StringBuilder(seed);
        while (sb.length() < passwordStart + passwordLength) {
            var idx = n - 1;
            var part = sb.substring(idx, idx + n);
            for (int i = part.length() - 1; i >= 0; --i) {
                sb.append(part.charAt(i));
            }
            ++n;
        }
        return sb.substring(passwordStart - 1, passwordStart - 1 + passwordLength);
    }

    String part2(List<String> lines) {
        var seed = lines.get(0).split(": ")[1];
        long offset = 100000000000000L;
//        long offset = 0;
        var passwordStart = Integer.parseInt(lines.get(1).split(": ")[1]) + offset;
        var passwordLength = Integer.parseInt(lines.get(2).split(": ")[1]);
        var seedLength = seed.length();
//        System.out.println("Seed: " + seed);
//        System.out.println("Seed length: " + seedLength);
//        System.out.println("Password start: " + passwordStart);
//        System.out.println("Password length: " + passwordLength);
        // n1 = 1
        // length = seedLength + n
        // n2 = 2
        // length = seedLength + n1 + n2
        // nn
        // length = seedLength + n*(n+1)/2
        var increment = offset / 10000;
//        var increment = 1;
        var iterations = 0L;
        long neededLength = passwordStart + passwordLength - 1;
        while (increment > 0) {
            var newIterations = iterations + increment;
            var length = seedLength + newIterations * (newIterations + 1) / 2;
            if (length < neededLength) {
                iterations = newIterations;
                continue;
            }
            increment /= 10;
        }
        iterations += 1;
//        System.out.println("Needed iterations: " + iterations);
        // iter 1:
        // a (pos 1)
        // 6 -> 5 + 1
        // L1 = 6
        // iter 2:
        // c (pos 3)
        // 7 -> L1 + 1
        // b (pos 2)
        // 8 -> L1 + 2
        // L2 = 8
        // iter 3:
        // e (pos 5)
        // 9 -> L2 + 1
        // d (pos 5)
        // 10 -> L2 + 2
        // c (pos 4)
        // 11 -> L2 + 3
        // L3 = 11
        // L_prev + 2*N - p_prev = p_next
        // 5 + 2*1 - 1 = 6
        // 6 + 2*2 - 3 = 7
        // 6 + 2*2 - 2 = 8
        // 8 + 3*2 - 5 = 9
        // 8 + 3*2 - 4 = 10
        // 8 + 3*2 - 3 = 11
        // p_prev = 2*N - p_next + L_prev
        var result = new HashMap<Long, Long>();
        for (long i = 0; i < passwordLength; ++i) {
            var idx = passwordStart + i;
            result.put(idx, idx);
        }
        while (iterations > 0) {
            for (var key : result.keySet()) {
                var cur = result.get(key);
                if (cur <= seedLength) {
                    continue;
                }
                long prevLength = seedLength + (iterations - 1) * iterations / 2;
                if (cur > prevLength) {
                    var prev = 2 * iterations - cur + prevLength;
                    result.put(key, prev);
                }
            }
            --iterations;
        }
//        System.out.println(result);
        var sb = new StringBuilder();
        for (var k : result.keySet().stream().sorted(Long::compareTo).toList()) {
            sb.append(seed.charAt((int) (result.get(k) - 1)));
        }
        return sb.toString();
    }

    static void main(String[] args) {
        new Day08().execute();
    }
}
