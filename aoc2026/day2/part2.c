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

    unsigned sizes[6] = {0};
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
            sizes[0]++;
            break;
        case 'o':
            sizes[1]++;
            break;
        case 'y':
            sizes[2]++;
            break;
        case 'g':
            sizes[3]++;
            break;
        case 'b':
            sizes[4]++;
            break;
        case 'v':
            sizes[5]++;
            break;
        default:
            continue;
        }
    }

    char current_index = 0;
    unsigned total = 0;
    sizes[0]++; // starting point
    while (1) {
        sizes[current_index]--;

        if (sizes[current_index] > 0) {
            printf("consuming %d '%c'\n", sizes[current_index] , waypoints[current_index]);

            total += sizes[current_index] * 6;
            sizes[current_index] = 0;
        }
        
        // find out next 
        int max_shift = -1, max_index = -1;
        for (int i = 0; i < 6; i++) {
            int s = shift(waypoints[current_index], waypoints[i]);
            if (sizes[i] != 0 && max_shift < s) {
                max_shift = s;
                max_index = i;
            }
        }

        if (max_index == -1) {
            break;
        }

        total += max_shift;
        current_index = max_index;

        printf("coming to '%c'\n", waypoints[current_index]);
    }

    printf("part2: %d\n", total);

    fclose(file);
}
