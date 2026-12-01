#include <stdio.h>
#include <stdlib.h>

typedef struct Pair Pair;

struct Pair {
    int number;
    int count;
};

int pair_comparator(const void *a, const void *b) {
    Pair *ap = (Pair *)a;
    Pair *bp = (Pair *)b;

    return bp->count - ap->count;
}

int main() {
    FILE *f = fopen("input.txt", "rt");
    if (f == NULL) {
        printf("Could not open input file\n");
        return 1;
    }

    int size = 0;
    int capacity = 10;
    Pair *pairs = calloc(capacity, sizeof(Pair));
    if (pairs == NULL) {
	    printf("Could not allocate memory\n");
	    return 1;
    }

    while(1) {
        int number;
        int result = fscanf(f, "%d\n", &number);

        if (result == EOF) {
            break;
        }
        if (result == 0) {
            printf("Error while reading input file\n");
            break;
        }

	if (size == capacity) {
		capacity *= 2; 
		pairs = realloc(pairs, capacity);
	}

	int found = 0;
	for (int i = 0; i < size; i++) {
	    if (pairs[i].number == number) {
		pairs[i].count++;
		found = 1;
		break;
	    }
	}
	if (found) {
		continue;
	}

        pairs[size] = (Pair) { .number = number, .count = 1 };
	size++;
    }

    fclose(f);

    qsort(pairs, size, sizeof(Pair), pair_comparator);

    // First part
    int result = 1;
    for (int j = 0; j < 3; j++) {
        result *= pairs[j].number;
    }
    printf("First part: %d\n", result);

    // Second part
    result = 1;
    for (int j = size - 1; j > size - 4; j--) {
        result *= pairs[j].number;
    }
    printf("Second part: %d\n", result);

    return 0;
}
