#include <stdio.h>
#include <stdlib.h>

typedef struct Pair Pair;

struct Pair {
    int number;
    int count;

    Pair *next;
};

Pair * add_or_incr(Pair *pairs, int number) {
    Pair *first = pairs;
    Pair *prev = NULL;

    while (pairs != NULL) {
        if (pairs->number == number) {
            pairs->count += 1;
            return first;
        }

        prev = pairs;
        pairs = pairs->next;
    }

    Pair *new = (Pair *)malloc(sizeof(Pair));
    new->number = number;
    new->count = 1;
    new->next = NULL;

    if (prev == NULL) {
        return new;
    }
    prev->next = new; 
    return first;
}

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

    Pair *pairs = NULL;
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

        pairs = add_or_incr(pairs, number);
    }

    fclose(f);


    /* to array */
    int size = 0;
    Pair *tmp = pairs;
    while (tmp != NULL) {
        size += 1;
        tmp = tmp->next;
    }

    Pair *pair_array = (Pair *)malloc(sizeof(Pair) * size);
    tmp = pairs;
    int i = 0;
    while (tmp != NULL) {
        pair_array[i++] = *tmp;
        tmp = tmp->next;
    }

    qsort(pair_array, size, sizeof(Pair), pair_comparator);

    // First part
    int result = 1;
    for (int j = 0; j < 3; j++) {
        result *= pair_array[j].number;
    }
    printf("First part: %d\n", result);

    // Second part
    result = 1;
    for (int j = size - 1; j > size - 4; j--) {
        result *= pair_array[j].number;
    }
    printf("Second part: %d\n", result);

    return 0;
}
