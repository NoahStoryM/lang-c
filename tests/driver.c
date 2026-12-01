/* Test host: stdin and stdout are complete binary memory images. */
#include <errno.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

int lc_run(unsigned char *memory, size_t size, const size_t *args, size_t count);

int main(int argc, char **argv) {
    unsigned char memory[256];
    size_t offsets[3];
    size_t count = (size_t)(argc - 1);
    if (count > 3) return 2;
    for (size_t i = 0; i < count; i++) {
        const char *s = argv[i + 1];
        char *end;
        errno = 0;
        unsigned long n = strtoul(s, &end, 10);
        if (*s < '0' || *s > '9' || *end || errno || n > SIZE_MAX) return 2;
        offsets[i] = (size_t)n;
    }

    size_t size = fread(memory, 1, sizeof memory, stdin);
    if (getchar() != EOF || ferror(stdin)) return 2;
    int ok = lc_run(memory, size, offsets, count);
    if (fwrite(memory, 1, size, stdout) != size) return 2;
    return ok ? 0 : 1;
}
