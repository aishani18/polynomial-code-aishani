#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>

#define MAX_DIGITS 1000
#define MAX_ROOTS 100
#define MAX_VALUE_LEN 1024

// ======= BigInt struct and functions (same as before) ========

typedef struct {
    int digits[MAX_DIGITS]; // digits in reverse order (least significant first)
    int length;             // number of digits
    int sign;               // 1 or -1
} BigInt;

void bigint_init(BigInt *n) {
    n->length = 1;
    n->sign = 1;
    memset(n->digits, 0, sizeof(n->digits));
}

void bigint_print(const BigInt *n) {
    if (n->sign == -1) printf("-");
    for (int i = n->length - 1; i >= 0; i--)
        printf("%d", n->digits[i]);
}

void bigint_trim(BigInt *n) {
    while (n->length > 1 && n->digits[n->length - 1] == 0)
        n->length--;
    if (n->length == 1 && n->digits[0] == 0)
        n->sign = 1; // zero always positive
}

void bigint_copy(BigInt *dst, const BigInt *src) {
    dst->length = src->length;
    dst->sign = src->sign;
    memcpy(dst->digits, src->digits, sizeof(int)*src->length);
}

int bigint_cmp_abs(const BigInt *a, const BigInt *b) {
    if (a->length < b->length) return -1;
    if (a->length > b->length) return 1;
    for (int i = a->length -1; i >=0; i--) {
        if (a->digits[i] < b->digits[i]) return -1;
        if (a->digits[i] > b->digits[i]) return 1;
    }
    return 0;
}

void bigint_add_abs(const BigInt *a, const BigInt *b, BigInt *c) {
    int carry = 0;
    int max_len = (a->length > b->length) ? a->length : b->length;
    for (int i = 0; i < max_len || carry; i++) {
        int ad = (i < a->length) ? a->digits[i] : 0;
        int bd = (i < b->length) ? b->digits[i] : 0;
        int sum = ad + bd + carry;
        if (i >= c->length) c->digits[i] = 0;
        c->digits[i] = sum % 10;
        carry = sum / 10;
    }
    c->length = max_len;
    if (carry) {
        if (c->length >= MAX_DIGITS) {
            fprintf(stderr,"BigInt overflow in addition\n");
            exit(1);
        }
        c->digits[c->length++] = carry;
    }
}

void bigint_sub_abs(const BigInt *a, const BigInt *b, BigInt *c) {
    int borrow = 0;
    for (int i = 0; i < a->length; i++) {
        int ad = a->digits[i];
        int bd = (i < b->length) ? b->digits[i] : 0;
        int diff = ad - bd - borrow;
        if (diff < 0) {
            diff += 10;
            borrow = 1;
        } else borrow = 0;
        c->digits[i] = diff;
    }
    c->length = a->length;
    bigint_trim(c);
}

void bigint_add(const BigInt *a, const BigInt *b, BigInt *c) {
    if (a->sign == b->sign) {
        c->sign = a->sign;
        bigint_add_abs(a, b, c);
    } else {
        int cmp = bigint_cmp_abs(a, b);
        if (cmp == 0) {
            bigint_init(c);
            return;
        } else if (cmp > 0) {
            c->sign = a->sign;
            bigint_sub_abs(a, b, c);
        } else {
            c->sign = b->sign;
            bigint_sub_abs(b, a, c);
        }
    }
    bigint_trim(c);
}

void bigint_sub(const BigInt *a, const BigInt *b, BigInt *c) {
    BigInt neg_b;
    bigint_copy(&neg_b, b);
    neg_b.sign = -neg_b.sign;
    bigint_add(a, &neg_b, c);
}

void bigint_mul_int(BigInt *n, int d) {
    if (d == 0) {
        bigint_init(n);
        return;
    }
    int carry = 0;
    for (int i = 0; i < n->length; i++) {
        int val = n->digits[i] * d + carry;
        n->digits[i] = val % 10;
        carry = val / 10;
    }
    while (carry) {
        if (n->length >= MAX_DIGITS) {
            fprintf(stderr,"BigInt overflow in mul_int\n");
            exit(1);
        }
        n->digits[n->length++] = carry % 10;
        carry /= 10;
    }
}

void bigint_mul_pow10(BigInt *n, int k) {
    if (n->length == 1 && n->digits[0] == 0) return;
    for (int i = n->length -1; i >=0; i--) {
        n->digits[i+k] = n->digits[i];
    }
    for (int i = 0; i < k; i++) n->digits[i] = 0;
    n->length += k;
    if (n->length > MAX_DIGITS) {
        fprintf(stderr,"BigInt overflow in mul_pow10\n");
        exit(1);
    }
}

void bigint_mul(const BigInt *a, const BigInt *b, BigInt *c) {
    bigint_init(c);
    c->sign = a->sign * b->sign;
    int max_len = a->length + b->length;
    if (max_len > MAX_DIGITS) {
        fprintf(stderr,"BigInt overflow in mul\n");
        exit(1);
    }
    for (int i = 0; i < max_len; i++)
        c->digits[i] = 0;
    for (int i = 0; i < a->length; i++) {
        int carry = 0;
        for (int j = 0; j < b->length || carry; j++) {
            long long cur = c->digits[i+j];
            if (j < b->length) cur += (long long)a->digits[i] * b->digits[j];
            cur += carry;
            c->digits[i+j] = (int)(cur % 10);
            carry = (int)(cur / 10);
        }
    }
    c->length = max_len;
    bigint_trim(c);
}

void bigint_add_int(BigInt *n, int d) {
    int carry = d;
    for (int i = 0; i < n->length && carry; i++) {
        int sum = n->digits[i] + carry;
        n->digits[i] = sum % 10;
        carry = sum / 10;
    }
    while (carry) {
        if (n->length >= MAX_DIGITS) {
            fprintf(stderr, "BigInt overflow in add_int\n");
            exit(1);
        }
        n->digits[n->length++] = carry % 10;
        carry /= 10;
    }
}

int char_to_digit(char c) {
    if (c >= '0' && c <= '9') return c - '0';
    if (c >= 'a' && c <= 'f') return 10 + (c - 'a');
    if (c >= 'A' && c <= 'F') return 10 + (c - 'A');
    fprintf(stderr, "Invalid digit '%c'\n", c);
    exit(1);
}

void bigint_from_base_str(BigInt *out, const char *str, int base) {
    bigint_init(out);
    int len = (int)strlen(str);
    for (int i = 0; i < len; i++) {
        int d = char_to_digit(str[i]);
        if (d >= base) {
            fprintf(stderr, "Digit '%c' invalid for base %d\n", str[i], base);
            exit(1);
        }
        bigint_mul_int(out, base);
        bigint_add_int(out, d);
    }
}

void poly_multiply_x_minus_root(BigInt *coeffs, int degree, const BigInt *root, BigInt *result) {
    BigInt tmp;
    for (int i = 0; i <= degree + 1; i++) {
        bigint_init(&result[i]);
    }
    for (int i = degree; i >= 0; i--) {
        bigint_add(&result[i+1], &coeffs[i], &result[i+1]);
        bigint_mul(&coeffs[i], root, &tmp);
        tmp.sign = -tmp.sign;
        bigint_add(&result[i], &tmp, &result[i]);
    }
}

typedef struct {
    int base;
    char value[MAX_VALUE_LEN];
} Root;


// --- New function to read whole file into string ---
char *read_file_to_string(const char *filename) {
    FILE *f = fopen(filename, "rb");
    if (!f) {
        perror("Cannot open file");
        return NULL;
    }
    fseek(f, 0, SEEK_END);
    long size = ftell(f);
    rewind(f);
    char *buffer = malloc(size + 1);
    if (!buffer) {
        fprintf(stderr, "Memory allocation failed\n");
        fclose(f);
        return NULL;
    }
    size_t read_size = fread(buffer, 1, size, f);
    fclose(f);
    buffer[read_size] = 0; // null terminate
    return buffer;
}

// Parse roots from JSON string into roots array, return count
int parse_json_roots_from_string(const char *json, Root roots[], int max_roots) {
    const char *p = strstr(json, "\"roots\"");
    if (!p) {
        fprintf(stderr, "\"roots\" not found in JSON\n");
        return -1;
    }
    p = strchr(p, '[');
    if (!p) {
        fprintf(stderr, "roots array not found\n");
        return -1;
    }
    p++; // skip '['

    int count = 0;

    while (*p && *p != ']') {
        // look for base
        const char *base_pos = strstr(p, "\"base\"");
        if (!base_pos || base_pos > strchr(p, ']')) break; // no more roots
        base_pos = strchr(base_pos, ':');
        if (!base_pos) break;
        base_pos++;
        while (isspace(*base_pos)) base_pos++;
        int base;
        if (sscanf(base_pos, "%d", &base) != 1) {
            fprintf(stderr, "Failed to parse base\n");
            return -1;
        }

        // look for value
        const char *val_pos = strstr(base_pos, "\"value\"");
        if (!val_pos) {
            fprintf(stderr, "value field not found\n");
            return -1;
        }
        val_pos = strchr(val_pos, '\"');
        if (!val_pos) return -1;
        val_pos++; // skip quote
        val_pos = strchr(val_pos, '\"');
        if (!val_pos) return -1;
        val_pos++; // start of value string

        const char *val_start = val_pos;
        const char *val_end = strchr(val_start, '\"');
        if (!val_end) {
            fprintf(stderr, "Unterminated value string\n");
            return -1;
        }
        size_t val_len = val_end - val_start;
        if (val_len >= MAX_VALUE_LEN) val_len = MAX_VALUE_LEN - 1;

        if (count >= max_roots) {
            fprintf(stderr, "Too many roots (max %d)\n", max_roots);
            return -1;
        }

        roots[count].base = base;
        strncpy(roots[count].value, val_start, val_len);
        roots[count].value[val_len] = 0;
        count++;

        p = val_end;
    }

    return count;
}

int main(int argc, char *argv[]) {
    if (argc < 2) {
        fprintf(stderr, "Usage: %s input.json\n", argv[0]);
        return 1;
    }

    char *json = read_file_to_string(argv[1]);
    if (!json) return 1;

    Root roots[MAX_ROOTS];
    int num_roots = parse_json_roots_from_string(json, roots, MAX_ROOTS);
    free(json);

    if (num_roots <= 0) {
        fprintf(stderr, "No roots parsed from JSON\n");
        return 1;
    }

    BigInt roots_bigint[MAX_ROOTS];
    for (int i = 0; i < num_roots; i++) {
        bigint_from_base_str(&roots_bigint[i], roots[i].value, roots[i].base);
    }

    BigInt poly_coeffs[MAX_ROOTS + 1];
    bigint_init(&poly_coeffs[0]);
    poly_coeffs[0].digits[0] = 1;
    poly_coeffs[0].length = 1;

    int degree = 0;

    for (int i = 0; i < num_roots; i++) {
        BigInt new_poly[MAX_ROOTS + 1];
        poly_multiply_x_minus_root(poly_coeffs, degree, &roots_bigint[i], new_poly);
        degree++;
        for (int j = 0; j <= degree; j++) {
            bigint_copy(&poly_coeffs[j], &new_poly[j]);
        }
    }

    printf("Polynomial coefficients:\n");
    for (int i = 0; i <= degree; i++) {
        printf("C[%d] = ", i);
        bigint_print(&poly_coeffs[i]);
        printf("\n");
    }

    return 0;
}
