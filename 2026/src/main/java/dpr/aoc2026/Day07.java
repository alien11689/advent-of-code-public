package dpr.aoc2026;

import dpr.commons.Day;
import dpr.commons.Point2D;
import dpr.commons.Util;

import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;

public class Day07 implements Day {
    @Override
    public int dayNum() {
        return 7;
    }

    @Override
    public void execute() {
        var lines = Util.getNotEmptyLinesFromFile(dayNum(), "input.txt");
        System.out.println(part1(lines));
        System.out.println(part2(lines));
    }

    record Instruction(String target, List<String> dependencies, String raw, Action action) {
        boolean execute(Map<String, Point2D> points) {
            if (!points.keySet().containsAll(dependencies)) {
                return false;
            }
            if (points.keySet().containsAll(dependencies) && points.containsKey(target)) {
                return true;
            }
            action.execute(this, points);
            return true;
        }
    }

    interface Action {
        void execute(Instruction instruction, Map<String, Point2D> points);
    }

    record Point(long x, long y) {
    }

    String part1(List<String> lines) {
        var locations = new HashMap<String, Point2D>();
        var instructions = new HashSet<Instruction>();

        lines.forEach(line -> {
            String[] parts = line.split(" ");
            if (line.contains("is at")) {
                String[] coords = parts[3].split(",");
                locations.put(parts[0], new Point2D(Integer.parseInt(coords[0]), Integer.parseInt(coords[1])));
            } else if (parts[3].equals("from")) {
                String[] coords = parts[2].split(",");
                instructions.add(new Instruction(parts[0], List.of(parts[4]), line, (instruction, points) -> {
                    var from = points.get(instruction.dependencies.get(0));
                    var to = from.move(Integer.parseInt(coords[0]), Integer.parseInt(coords[1]));
                    points.put(instruction.target, to);
                }));
                instructions.add(new Instruction(parts[4], List.of(parts[0]), line, (instruction, points) -> {
                    var from = points.get(instruction.dependencies.get(0));
                    var to = from.move(-Integer.parseInt(coords[0]), -Integer.parseInt(coords[1]));
                    points.put(instruction.target, to);
                }));
            } else if (line.contains("is between")) {
                instructions.add(new Instruction(parts[0], List.of(parts[3], parts[5]), line, (instruction, points) -> {
                    var from1 = points.get(instruction.dependencies.get(0));
                    var from2 = points.get(instruction.dependencies.get(1));
                    var dx = (from2.getX() - from1.getX()) / 2;
                    var dy = (from2.getY() - from1.getY()) / 2;
                    var to = from1.move(dx, dy);
                    points.put(instruction.target, to);
                }));
            } else {
                throw new RuntimeException("Unparsable instruction " + line);
            }
        });

        while (!locations.containsKey("SHOVEL")) {
            var instructionsToDrop = new HashSet<Instruction>();
            for (Instruction instruction : instructions) {
                boolean executed = instruction.execute(locations);
                if (executed) {
                    instructionsToDrop.add(instruction);
                }
            }
            instructions.removeAll(instructionsToDrop);
        }

        Point2D shovel = locations.get("SHOVEL");
        return shovel.getX() + "," + shovel.getY();
    }

    String part2(List<String> lines) {
        var locations = new HashMap<String, Point2D>();
        var instructions = new HashSet<Instruction>();

        lines.forEach(line -> {
            String[] parts = line.split(" ");
            if (line.contains("is at")) {
                String[] coords = parts[3].split(",");
                locations.put(parts[0], new Point2D(Integer.parseInt(coords[0]), Integer.parseInt(coords[1])));
            } else if (parts[3].equals("from")) {
                String[] coords = parts[2].split(",");
                instructions.add(new Instruction(parts[0], List.of(parts[4]), line, (instruction, points) -> {
                    var from = points.get(instruction.dependencies.get(0));
                    var to = from.move(Integer.parseInt(coords[0]), Integer.parseInt(coords[1]));
                    points.put(instruction.target, to);
                }));
                instructions.add(new Instruction(parts[4], List.of(parts[0]), line + " (reversed)", (instruction, points) -> {
                    var from = points.get(instruction.dependencies.get(0));
                    var to = from.move(-Integer.parseInt(coords[0]), -Integer.parseInt(coords[1]));
                    points.put(instruction.target, to);
                }));
            } else if (line.contains("is between")) {
                // target = a + (b - a) / 2
                // 2 * target = 2 * a + b - a
                // 2 * target = a + b
                // a = 2 * target - b
                // b = 2 * target - a
                instructions.add(new Instruction(parts[0], List.of(parts[3], parts[5]), line, (instruction, points) -> {
                    var from1 = points.get(instruction.dependencies.get(0));
                    var from2 = points.get(instruction.dependencies.get(1));
                    var dx = (from2.getX() - from1.getX()) / 2;
                    var dy = (from2.getY() - from1.getY()) / 2;
                    var to = from1.move(dx, dy);
                    points.put(instruction.target, to);
                }));
                instructions.add(new Instruction(parts[3], List.of(parts[0], parts[5]), line + " (first dep)", (instruction, points) -> {
                    var target = points.get(instruction.dependencies.get(0));
                    var b = points.get(instruction.dependencies.get(1));
                    var a = target.move(-b.getX(), -b.getY()).move(target.getX(), target.getY());
                    points.put(instruction.target, a);
                }));
                instructions.add(new Instruction(parts[5], List.of(parts[0], parts[3]), line + " (second dep)", (instruction, points) -> {
                    var target = points.get(instruction.dependencies.get(0));
                    var a = points.get(instruction.dependencies.get(1));
                    var b = target.move(-a.getX(), -a.getY()).move(target.getX(), target.getY());
                    points.put(instruction.target, b);
                }));
            } else {
                throw new RuntimeException("Unparsable instruction " + line);
            }
        });

        // Finding similar
        record Between(String a, String b, String c) {
        }
        var betweens = lines.stream().filter(line -> line.contains("is between"))
                .map(line -> {
                    var parts = line.split(" ");
                    return new Between(parts[0], parts[3], parts[5]);
                }).collect(Collectors.toSet());
        for (var b1 : betweens) {
            for (var b2 : betweens) {
                if (b1.equals(b2)) {
                    continue;
                }
                if (b1.a.equals(b2.a) && b1.b.equals(b2.b)) {
//                    System.out.println(b1 + " ----- " + b2);
                    instructions.add(new Instruction(b1.c, List.of(b2.c), b1.c + " is just " + b2.c, (instruction, pp) -> {
                        pp.put(instruction.target, pp.get(instruction.dependencies.get(0)));
                    }));
                    instructions.add(new Instruction(b2.c, List.of(b1.c), b1.c + " is just " + b2.c + " (reversed)", (instruction, pp) -> {
                        pp.put(instruction.target, pp.get(instruction.dependencies.get(0)));
                    }));
                }
                if (b1.a.equals(b2.a) && b1.c.equals(b2.c)) {
//                    System.out.println(b1 + " ----- " + b2);
                    instructions.add(new Instruction(b1.b, List.of(b2.b), b1.b + " is just " + b2.b, (instruction, pp) -> {
                        pp.put(instruction.target, pp.get(instruction.dependencies.get(0)));
                    }));
                    instructions.add(new Instruction(b2.b, List.of(b1.b), b1.b + " is just " + b2.b + " (reversed)", (instruction, pp) -> {
                        pp.put(instruction.target, pp.get(instruction.dependencies.get(0)));
                    }));
                }
                if (b1.c.equals(b2.c) && b1.b.equals(b2.b)) {
//                    System.out.println(b1 + " ----- " + b2);
                    instructions.add(new Instruction(b1.a, List.of(b2.a), b1.a + " is just " + b2.a, (instruction, pp) -> {
                        pp.put(instruction.target, pp.get(instruction.dependencies.get(0)));
                    }));
                    instructions.add(new Instruction(b2.a, List.of(b1.a), b1.a + " is just " + b2.a + " (reversed)", (instruction, pp) -> {
                        pp.put(instruction.target, pp.get(instruction.dependencies.get(0)));
                    }));
                }
            }
        }

        record IsFrom(String a, String b, String diff) {
        }
        var isFrom = lines.stream().filter(line -> line.contains("from"))
                .map(line -> {
                    var parts = line.split(" ");
                    return new IsFrom(parts[0], parts[4], parts[2]);
                }).collect(Collectors.toSet());
        for (var b1 : isFrom) {
            for (var b2 : isFrom) {
                if (b1.equals(b2)) {
                    continue;
                }
                if (b1.a.equals(b2.a) && b1.diff.equals(b2.diff)) {
//                    System.out.println(b1 + " ----- " + b2);
                    instructions.add(new Instruction(b1.b, List.of(b2.b), b1.b + " is just " + b2.b, (instruction, pp) -> {
                        pp.put(instruction.target, pp.get(instruction.dependencies.get(0)));
                    }));
                    instructions.add(new Instruction(b2.b, List.of(b1.b), b1.b + " is just " + b2.b + " (reversed)", (instruction, pp) -> {
                        pp.put(instruction.target, pp.get(instruction.dependencies.get(0)));
                    }));
                }
                if (b1.diff.equals(b2.diff) && b1.b.equals(b2.b)) {
//                    System.out.println(b1 + " ----- " + b2);
                    instructions.add(new Instruction(b1.a, List.of(b2.a), b1.a + " is just " + b2.a, (instruction, pp) -> {
                        pp.put(instruction.target, pp.get(instruction.dependencies.get(0)));
                    }));
                    instructions.add(new Instruction(b2.a, List.of(b1.a), b1.a + " is just " + b2.a + " (reversed)", (instruction, pp) -> {
                        pp.put(instruction.target, pp.get(instruction.dependencies.get(0)));
                    }));
                }
            }
        }

        // a + diff1 = b
        // a + diff2 = c

        // a = b - diff1

        // c = b - diff1 + diff2
        // b = c - diff2 + diff1

        // TODO add this

        while (!locations.containsKey("X")) {
            var instructionsToDrop = new HashSet<Instruction>();
            for (Instruction instruction : instructions) {
                boolean executed = instruction.execute(locations);
                if (executed) {
                    instructionsToDrop.add(instruction);
                }
            }
            instructions.removeAll(instructionsToDrop);
            if (instructionsToDrop.isEmpty()) {
                break;
            }
        }
        System.out.println("Found points: " + locations.size());
        System.out.println("Unused instructions: " + instructions.size());

        System.out.println(locations);
//        var knownPoints = new HashMap<String, Integer>();
//        instructions.forEach(i -> {
//            if (!i.raw.contains(")")) {
//                int known = 0;
//                if (locations.containsKey(i.target)) {
//                    knownPoints.put(i.target, knownPoints.getOrDefault(i.target, 0) + 1);
//                    System.out.println(" " + (++known) + ": " + i.target + " in a known point");
//                }
//                for (var dep : i.dependencies) {
//                    if (locations.containsKey(dep)) {
//                        knownPoints.put(dep, knownPoints.getOrDefault(dep, 0) + 1);
//                        System.out.println(" " + (++known) + ": " + dep + " in a known point");
//                    }
//                }
////                if (known > 0) {
////                    System.out.println(i.raw);
////                }
//            }
//        });
//        var interesting = knownPoints.entrySet().stream().filter(e -> e.getValue() > 1).map(e -> e.getKey()).collect(Collectors.toSet());
//        System.out.println(knownPoints);
//        System.out.println(interesting);
//        instructions.forEach(i -> {
//            if (!i.raw.contains(")") && (interesting.contains(i.target) || interesting.stream().anyMatch(dep -> i.dependencies.contains(dep)))) {
//                System.out.println(i.raw);
//            }
//        });

        // X -> WJB
        // WJB -> FFQ
        // FFQ -> PCPGM
        // FFQ -> SGVMND

        // PCPGM -> DPRDB
        // PCPGM -> SWF

        // SGVMND -> BPHQQB
        // SGVMND -> FDKC

        // DPRDB -> DC
        // DPRDB -> VMGG


        // HSB -- GCJDGM -- JVBPJR
        // BS  -- GCJDGM -- RSPJHK

        // DKDM -- SVSHDH -- PKVQCH
        // NSH  -- JRMN   -- SVSHDH

        // SMNVBM -- CNFC -- MRFCBT
        // MFFFDH -- WV   -- MRFCBT

//        Point2D target = locations.get("X");
//        return target.getX() + "," + target.getY();
        return "" + locations.get("X");
    }

    static void main(String[] args) {
        new Day07().execute();
    }
}
