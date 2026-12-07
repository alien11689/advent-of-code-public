package dpr.aoc2026;

import com.microsoft.z3.BoolExpr;
import com.microsoft.z3.Context;
import com.microsoft.z3.IntExpr;
import dpr.commons.Day;
import dpr.commons.Point2D;
import dpr.commons.Util;

import java.util.ArrayList;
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

    String part1(List<String> lines) {
        return solveZ3(lines, "SHOVEL");
    }

    String part2(List<String> lines) {
        return solveZ3(lines, "X");
    }

    private String solveZ3(List<String> lines, String toSolve) {
        try (var ctx = new Context()) {
            var solver = ctx.mkSolver();
            var booleanExpr = new ArrayList<BoolExpr>();
            lines.forEach(line -> {
                String[] parts = line.split(" ");
                if (line.contains("is at")) {
                    String[] coords = parts[3].split(",");
                    var x = ctx.mkIntConst(parts[0] + "x");
                    var y = ctx.mkIntConst(parts[0] + "y");
                    booleanExpr.add(ctx.mkEq(x, ctx.mkInt(Integer.parseInt(coords[0]))));
                    booleanExpr.add(ctx.mkEq(y, ctx.mkInt(Integer.parseInt(coords[1]))));
                } else if (parts[3].equals("from")) {
                    String[] coords = parts[2].split(",");
                    String target = parts[0];
                    String origin = parts[4];
                    var targetX = ctx.mkIntConst(target + "x");
                    var targetY = ctx.mkIntConst(target + "y");
                    var originX = ctx.mkIntConst(origin + "x");
                    var originY = ctx.mkIntConst(origin + "y");
                    booleanExpr.add(ctx.mkEq(ctx.mkAdd(originX, ctx.mkInt(Integer.parseInt(coords[0]))), targetX));
                    booleanExpr.add(ctx.mkEq(ctx.mkAdd(originY, ctx.mkInt(Integer.parseInt(coords[1]))), targetY));
                } else if (line.contains("is between")) {
                    String target = parts[0];
                    String from1 = parts[3];
                    String from2 = parts[5];
                    var targetX = ctx.mkIntConst(target + "x");
                    var targetY = ctx.mkIntConst(target + "y");
                    var from1X = ctx.mkIntConst(from1 + "x");
                    var from1Y = ctx.mkIntConst(from1 + "y");
                    var from2X = ctx.mkIntConst(from2 + "x");
                    var from2Y = ctx.mkIntConst(from2 + "y");
                    booleanExpr.add(ctx.mkEq(ctx.mkDiv(ctx.mkAdd(from2X, from1X), ctx.mkInt(2)), targetX));
                    booleanExpr.add(ctx.mkEq(ctx.mkDiv(ctx.mkAdd(from2Y, from1Y), ctx.mkInt(2)), targetY));
                } else {
                    throw new RuntimeException("Unparsable instruction " + line);
                }
            });
            solver.add(booleanExpr.toArray(new BoolExpr[0]));
            System.out.println(solver.check());
            String xx = solver.getModel().eval(ctx.mkIntConst(toSolve + "x"), true).toString();
            String xy = solver.getModel().eval(ctx.mkIntConst(toSolve + "y"), true).toString();
            return xx + "," + xy;
        }
    }

    static void main(String[] args) {
        new Day07().execute();
    }
}
