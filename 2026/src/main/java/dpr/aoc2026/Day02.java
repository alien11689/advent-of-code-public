package dpr.aoc2026;

import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import dpr.commons.Day;
import dpr.commons.Util;

public class Day02 implements Day {
    @Override
    public int dayNum() {
        return 2;
    }

    @Override
    public void execute() {
        var lines = Util.getNotEmptyLinesFromFile(dayNum(), "input.txt");
        System.out.println(part1(lines.getFirst()));
        System.out.println(part2(lines.getFirst()));
    }

    record Move(char from, char to) {}

    long part1(String input) {
        var paths = buildPaths();
        char cur = 'r';
        long size = 0;
        for(char next : input.toCharArray()) {
            size += paths.get(new Move(cur, next));
            cur = next;
        }
        return size;
    }

    private static Map<Move, Integer> buildPaths() {
        var order = "roygbv";
        var paths = new HashMap<Move, Integer>();
        for(int i = 0; i < order.length(); ++i){
            char cur = order.charAt(i);
            paths.put(new Move(cur, cur), order.length());
            int nextIdx = i + 1;
            while (order.charAt(nextIdx % order.length()) != cur) {
                char next = order.charAt(nextIdx % order.length());
                paths.put(new Move(cur, next), nextIdx - i);
                ++nextIdx;
            }
        }
        return paths;
    }

    long part2(String input) {
        var paths = buildPaths();
        var availableChars = buildAvailableChars(input);
        char cur = 'r';
        long size = 0;
        while(!availableChars.isEmpty()){
            char finalCur = cur;
            var list = paths.entrySet().stream().filter(e -> e.getKey().from == finalCur).sorted(Map.Entry.comparingByValue(Comparator.reverseOrder())).toList();
            for (var entry : list){
                char next = entry.getKey().to;
                if (availableChars.containsKey(next)){
                    size += entry.getValue();
                    cur = next;
                    availableChars.put(next, availableChars.get(next) - 1);
                    if(availableChars.get(next) == 0){
                        availableChars.remove(next);
                    }
                    break;
                }
            }
        }
        return size;
    }

    private Map<Character, Integer> buildAvailableChars(String input) {
        var map = new HashMap<Character, Integer>();
        for (char c : input.toCharArray()) {
            map.put(c, map.getOrDefault(c, 0) + 1);
        }
        return map;
    }

    static void main(String[] args) {
        new Day02().execute();
    }
}
