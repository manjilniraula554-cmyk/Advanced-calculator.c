#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <math.h>

#define PI 3.14159265358979323846
#define HIST 20

static const char *p;              /* current position in the input */
static const char *error;          /* first error found, or NULL */
static int degrees = 1;            /* 1 = degrees, 0 = radians */
static double ans = 0;
static double vars[26];            /* variables a-z */
static int depth = 0;              /* guards against very deep nesting */

static double expression(void);
static double unary(void);

static void fail(const char *msg) { if (!error) error = msg; }

static void skip(void) { while (isspace((unsigned char)*p)) p++; }

static int eat(char c) {
    skip();
    if (*p == c) { p++; return 1; }
    return 0;
}

static double toRad(double x)   { return degrees ? x * PI / 180 : x; }
static double fromRad(double x) { return degrees ? x * 180 / PI : x; }

static double factorial(double n) {
    if (n < 0 || n > 170 || n != floor(n)) { fail("factorial needs a whole number 0-170"); return 0; }
    double f = 1;
    for (int i = 2; i <= (int)n; i++) f *= i;
    return f;
}

static double nCr(double n, double r, int ordered) {
    if (n < 0 || r < 0 || r > n || n > 1000 || n != floor(n) || r != floor(r)) {
        fail("need whole numbers with 0 <= r <= n <= 1000");
        return 0;
    }
    double x = 1;
    for (int i = 0; i < (int)r; i++)
        x = ordered ? x * (n - i) : x * (n - i) / (i + 1);
    return x;
}

static double callFunction(const char *name, double x, double y, int args) {
    if (args == 2) {
        if (!strcmp(name, "ncr")) return nCr(x, y, 0);
        if (!strcmp(name, "npr")) return nCr(x, y, 1);
        if (!strcmp(name, "max")) return fmax(x, y);
        if (!strcmp(name, "min")) return fmin(x, y);
    } else {
        if (!strcmp(name, "sin"))   return sin(toRad(x));
        if (!strcmp(name, "cos"))   return cos(toRad(x));
        if (!strcmp(name, "tan")) {
            if (fabs(cos(toRad(x))) < 1e-12) fail("tan is undefined here");
            return tan(toRad(x));
        }
        if (!strcmp(name, "asin"))  return fromRad(asin(x));
        if (!strcmp(name, "acos"))  return fromRad(acos(x));
        if (!strcmp(name, "atan"))  return fromRad(atan(x));
        if (!strcmp(name, "sinh"))  return sinh(x);
        if (!strcmp(name, "cosh"))  return cosh(x);
        if (!strcmp(name, "tanh"))  return tanh(x);
        if (!strcmp(name, "sqrt"))  return sqrt(x);
        if (!strcmp(name, "cbrt"))  return cbrt(x);
        if (!strcmp(name, "log"))   return log10(x);
        if (!strcmp(name, "ln"))    return log(x);
        if (!strcmp(name, "exp"))   return exp(x);
        if (!strcmp(name, "abs"))   return fabs(x);
        if (!strcmp(name, "floor")) return floor(x);
        if (!strcmp(name, "ceil"))  return ceil(x);
        if (!strcmp(name, "round")) return round(x);
    }
    fail("unknown function or wrong number of arguments");
    return 0;
}

/* number, constant, variable, function or (expression) */
static double primary(void) {
    skip();
    if (eat('(')) {
        double v = expression();
        if (!eat(')')) fail("missing )");
        return v;
    }
    if (isdigit((unsigned char)*p) || *p == '.') {
        char *end;
        double v = strtod(p, &end);
        if (end == p) { fail("bad number"); return 0; }
        p = end;
        return v;
    }
    if (isalpha((unsigned char)*p)) {
        char name[16];
        int n = 0;
        while (isalpha((unsigned char)*p)) {
            if (n < 15) name[n++] = (char)tolower((unsigned char)*p);
            p++;
        }
        name[n] = '\0';

        if (!strcmp(name, "pi"))  return PI;
        if (!strcmp(name, "e"))   return exp(1.0);
        if (!strcmp(name, "ans")) return ans;

        if (eat('(')) {
            double x = expression(), y = 0;
            int args = 1;
            if (eat(',')) { y = expression(); args = 2; }
            if (!eat(')')) fail("missing )");
            return callFunction(name, x, y, args);
        }
        if (n == 1) return vars[name[0] - 'a'];
    }
    fail("syntax error");
    return 0;
}

static double postfix(void) {
    double v = primary();
    while (eat('!')) v = factorial(v);
    return v;
}

/* ^ is right associative and binds tighter than a leading minus */
static double power(void) {
    double v = postfix();
    if (eat('^')) v = pow(v, unary());
    return v;
}

static double unary(void) {
    double v;
    if (++depth > 200) { fail("expression too deeply nested"); depth--; return 0; }
    if (eat('-'))      v = -unary();
    else if (eat('+')) v = unary();
    else               v = power();
    depth--;
    return v;
}

static double term(void) {
    double v = unary();
    for (;;) {
        if (eat('*')) v *= unary();
        else if (eat('/')) {
            double d = unary();
            if (d == 0) fail("division by zero"); else v /= d;
        } else if (eat('%')) {
            double d = unary();
            if (d == 0) fail("division by zero"); else v = fmod(v, d);
        } else return v;
    }
}

static double expression(void) {
    double v = term();
    for (;;) {
        if (eat('+'))      v += term();
        else if (eat('-')) v -= term();
        else return v;
    }
}

static void help(void) {
    printf("Operators : + - * / %% ^ ! ( )\n"
           "Functions : sin cos tan asin acos atan sinh cosh tanh\n"
           "            sqrt cbrt log ln exp abs floor ceil round\n"
           "            ncr(n,r) npr(n,r) max(a,b) min(a,b)\n"
           "Constants : pi e ans\n"
           "Variables : x = 5   (single letters, except e)\n"
           "Commands  : deg rad history help quit\n");
}

int main(void) {
    char line[256], history[HIST][300];
    int count = 0;

    printf("ADVANCED SCIENTIFIC CALCULATOR (type help)\n");
    for (;;) {
        printf("[%s] > ", degrees ? "DEG" : "RAD");
        if (!fgets(line, sizeof line, stdin)) break;
        if (!strchr(line, '\n') && !feof(stdin)) {
            int c;
            while ((c = getchar()) != '\n' && c != EOF) ;
            printf("Error: input too long\n");
            continue;
        }
        line[strcspn(line, "\n")] = '\0';

        if (!line[0]) continue;
        if (!strcmp(line, "quit")) break;
        if (!strcmp(line, "help")) { help(); continue; }
        if (!strcmp(line, "deg"))  { degrees = 1; continue; }
        if (!strcmp(line, "rad"))  { degrees = 0; continue; }
        if (!strcmp(line, "history")) {
            for (int i = count > HIST ? count - HIST : 0; i < count; i++)
                printf("%d) %s\n", i + 1, history[i % HIST]);
            continue;
        }

        p = line;
        error = NULL;
        depth = 0;
        skip();

        /* assignment such as x = 2*pi */
        int target = -1;
        if (isalpha((unsigned char)*p)) {
            const char *q = p + 1;
            while (isspace((unsigned char)*q)) q++;
            if (*q == '=') {
                target = tolower((unsigned char)*p) - 'a';
                if (target == 'e' - 'a') fail("e is a constant");
                p = q + 1;
            }
        }

        double result = expression();
        skip();
        if (*p) fail("unexpected character");
        if (!isfinite(result)) fail("result is undefined or too large");

        if (error) { printf("Error: %s\n", error); continue; }

        ans = result;
        if (target >= 0) vars[target] = result;
        printf("= %.10g\n", result);
        snprintf(history[count % HIST], sizeof history[0], "%s = %.10g", line, result);
        count++;
    }
    return 0;
}
