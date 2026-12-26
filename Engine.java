package com.smartcalc.pro;
import java.util.*;

public class Engine {
    public final List<String> steps = new ArrayList<>();
    private String s; private int i; private double x; private boolean deg, log;

    public double eval(String expr, boolean degrees) { steps.clear(); log = true; deg = degrees; return run(expr, 0); }

    private double run(String expr, double xv) {
        s = expr.replace('×','*').replace('÷','/').replace('−','-').replace(" ",""); i = 0; x = xv;
        double v = sum();
        if (i != s.length()) throw new ArithmeticException("syntax");
        return check(v);
    }
    private static double check(double v) { if (Double.isNaN(v) || Double.isInfinite(v)) throw new ArithmeticException("math"); return v; }
    private double step(String what, double v) { check(v); if (log) steps.add(what + " = " + format(v)); return v; }
    private boolean eat(char c) { if (i < s.length() && s.charAt(i) == c) { i++; return true; } return false; }

    private double sum() {
        double v = term();
        while (true) {
            if (eat('+')) { double a = v, b = term(); v = a + b; if (Math.abs(v) < 1e-15 * Math.abs(a)) v = 0; step(format(a) + " + " + format(b), v); }
            else if (eat('-')) { double a = v, b = term(); v = a - b; if (Math.abs(v) < 1e-15 * Math.abs(a)) v = 0; step(format(a) + " − " + format(b), v); }
            else return v;
        }
    }
    private double term() {
        double v = unary();
        while (true) {
            double a = v;
            if (eat('*')) { double b = unary(); v = step(format(a) + " × " + format(b), a * b); }
            else if (eat('/')) { double b = unary(); v = step(format(a) + " ÷ " + format(b), a / b); }
            else if (i < s.length() && "(πexa√∛sctl0123456789".indexOf(s.charAt(i)) >= 0) { double b = unary(); v = step(format(a) + " × " + format(b), a * b); }
            else return v;
        }
    }
    private double unary() { if (eat('-')) return -unary(); if (eat('+')) return unary(); return choose(); }
    private double choose() {
        double v = power();
        while (true) {
            boolean p = eat('P');
            if (!p && !eat('C')) return v;
            double n = v, r = power();
            if (n < 0 || r < 0 || r > n || n != Math.rint(n) || r != Math.rint(r) || n > 10000) throw new ArithmeticException("nPr");
            double k = p ? r : Math.min(r, n - r), out = 1;
            for (int j = 0; j < k; j++) { out = p ? out * (n - j) : out * (n - j) / (j + 1); check(out); }
            v = step(format(n) + (p ? " P " : " C ") + format(r), p ? out : Math.rint(out));
        }
    }
    private double power() {
        double v = postfix();
        if (eat('^')) { double b = unary(); v = step(format(v) + " ^ " + format(b), Math.pow(v, b)); }
        return v;
    }
    private double postfix() {
        double v = primary();
        while (true) {
            if (eat('!')) {
                if (v < 0 || v != Math.rint(v) || v > 170) throw new ArithmeticException("factorial");
                double out = 1; for (int j = 2; j <= v; j++) out *= j;
                v = step(format(v) + "!", out);
            } else if (eat('%')) v = step(format(v) + "%", v / 100);
            else return v;
        }
    }
    private double primary() {
        if (eat('(')) { double v = sum(); if (!eat(')') && i < s.length()) throw new ArithmeticException("syntax"); return v; }
        if (eat('π')) return Math.PI;
        if (eat('e')) return Math.E;
        if (eat('x')) return x;
        if (eat('√')) { double a = primary(); return step("√" + format(a), Math.sqrt(a)); }
        if (eat('∛')) { double a = primary(); return step("∛" + format(a), Math.cbrt(a)); }
        int start = i;
        if (i < s.length() && Character.isLowerCase(s.charAt(i))) {
            while (i < s.length() && s.charAt(i) >= 'a' && s.charAt(i) <= 'z') i++;
            String f = s.substring(start, i);
            if (i >= s.length() || s.charAt(i) != '(') throw new ArithmeticException("syntax");
            double a = primary();
            return step(f + "(" + format(a) + ")", apply(f, a));
        }
        while (i < s.length() && (Character.isDigit(s.charAt(i)) || s.charAt(i) == '.')) i++;
        if (start == i) throw new ArithmeticException("syntax");
        if (eat('E')) { if (!eat('-')) eat('+'); while (i < s.length() && Character.isDigit(s.charAt(i))) i++; }
        try { return Double.parseDouble(s.substring(start, i)); } catch (NumberFormatException e) { throw new ArithmeticException("syntax"); }
    }
    private static double zero(double v) { return Math.abs(v) < 1e-15 ? 0 : v; }
    private double apply(String f, double a) {
        double r = deg ? Math.toRadians(a) : a, k = deg ? 180 / Math.PI : 1;
        switch (f) {
            case "sin": return zero(Math.sin(r));
            case "cos": return zero(Math.cos(r));
            case "tan": if (Math.abs(Math.cos(r)) < 1e-15) throw new ArithmeticException("tan"); return zero(Math.tan(r));
            case "asin": return Math.asin(a) * k;
            case "acos": return Math.acos(a) * k;
            case "atan": return Math.atan(a) * k;
            case "sinh": return Math.sinh(a);
            case "cosh": return Math.cosh(a);
            case "tanh": return Math.tanh(a);
            case "asinh": return Math.copySign(Math.log(Math.abs(a) + Math.sqrt(a * a + 1)), a);
            case "acosh": return Math.log(a + Math.sqrt(a * a - 1));
            case "atanh": return 0.5 * Math.log((1 + a) / (1 - a));
            case "log": return Math.log10(a);
            case "ln": return Math.log(a);
            default: throw new ArithmeticException("syntax");
        }
    }

    public static String format(double v) {
        if (v == 0) return "0";
        java.math.BigDecimal d = new java.math.BigDecimal(v).round(new java.math.MathContext(12)).stripTrailingZeros();
        double m = Math.abs(v);
        return m >= 1e-7 && m < 1e12 ? d.toPlainString() : d.toString().replace("E+", "E");
    }
    public static String fraction(double v) {
        if (Math.abs(v) > 1e9) return format(v);
        double a = Math.abs(v), r = a; long h = 1, h0 = 0, k = 0, k0 = 1;
        for (int n = 0; n < 30; n++) {
            long q = (long) Math.floor(r), h2 = q * h + h0, k2 = q * k + k0;
            if (k2 > 100000) break;
            h0 = h; h = h2; k0 = k; k = k2;
            if (Math.abs(a - (double) h / k) <= 1e-12 * Math.max(1, a)) return (v < 0 ? "-" : "") + h + (k == 1 ? "" : "/" + k);
            r = 1 / (r - q);
        }
        return format(v);
    }

    private double f(String[] side, double v) {
        try { return run(side[0], v) - run(side[1], v); } catch (ArithmeticException e) { return Double.NaN; }
    }
    /** Returns roots; null means every x satisfies the equation. */
    public List<String> solve(String equation, boolean degrees) {
        steps.clear(); log = false; deg = degrees;
        String[] p = equation.split("=", -1);
        if (p.length != 2 || p[0].isEmpty() || p[1].isEmpty()) throw new ArithmeticException("syntax");
        List<String> out = new ArrayList<>();
        double c = f(p, 0), p1 = f(p, 1), m = f(p, -1), a = (p1 + m) / 2 - c, b = (p1 - m) / 2;
        boolean quad = true;
        for (double t : new double[]{2, -3, 0.5, 7.3, -11.7, 23})
            if (!(Math.abs(f(p, t) - (a*t*t + b*t + c)) <= 1e-9 * (1 + Math.abs(a*t*t) + Math.abs(b*t) + Math.abs(c)))) { quad = false; break; }
        if (quad) {
            steps.add(format(a) + "x² + (" + format(b) + ")x + (" + format(c) + ") = 0");
            if (Math.abs(a) < 1e-12) {
                if (Math.abs(b) < 1e-12) return Math.abs(c) < 1e-12 ? null : out;
                out.add("x = " + format(-c / b));
            } else {
                double d = b*b - 4*a*c; steps.add("Δ = " + format(d));
                if (d < 0) { String re = format(-b / (2*a)), im = format(Math.sqrt(-d) / Math.abs(2*a)); out.add("x = " + re + " + " + im + "i"); out.add("x = " + re + " − " + im + "i"); }
                else { double q = -(b + Math.copySign(Math.sqrt(d), b)) / 2; out.add("x = " + format(q / a)); if (d > 0) out.add("x = " + format(c / q)); }
            }
            return out;
        }
        double prevX = -1000, prev = f(p, prevX);
        for (int n = 1; n <= 40000 && out.size() < 10; n++) {
            double nx = -1000 + n * 0.05, y = f(p, nx);
            if (y == 0 || prev * y < 0) {
                double lo = prevX, hi = nx;
                for (int j = 0; j < 80 && y != 0; j++) { double mid = (lo + hi) / 2; if (f(p, lo) * f(p, mid) <= 0) hi = mid; else lo = mid; }
                double root = y == 0 ? nx : (lo + hi) / 2;
                if (Math.abs(f(p, root)) < 1e-6) out.add("x ≈ " + format(Math.rint(root * 1e10) / 1e10));
            }
            prevX = nx; prev = y;
        }
        return out;
    }
}
