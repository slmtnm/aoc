#include <stdio.h>
#include <stdlib.h>

const char *waypoints = "roygbv";
const unsigned waypoints_size = 6;

unsigned shift(char from, char to) {
    unsigned from_index = 0;

    for (unsigned i = 0; i < waypoints_size; i++) {
        if (from == waypoints[i]) {
            from_index = i;
            break;
        }
    }

    unsigned steps = 1;
    while (waypoints[(from_index + steps) % waypoints_size] != to) {
        steps++;
    }

    return steps;
}

int main() {
    FILE *file = fopen("input.txt", "rt");
    if (file == NULL) {
        printf("Could not open input file\n"); 
        return 1;
    }

    char current = 'r';
    unsigned sum = 0;
    while (1) {
        char read;
        int result = fscanf(file, "%c", &read);

        if (result == EOF) {
            break;
        }
        if (result != 1) {
            printf("Could not read from input file \n"); 
            return 1;
        }

        switch (read) {
        case 'r':
        case 'o':
        case 'y':
        case 'g':
        case 'b':
        case 'v':
            break;
        default:
            continue;
        }

        sum += shift(current, read);

        current = read;
    }

    printf("Part 1: %d\n", sum);
    fclose(file);
}
