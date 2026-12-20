/*

The input is a program for the robot. The program is a string in which character
is one of the lowercase letters R, O, Y, G, B, or V; these characters are called
'waypoints'.

We need to find the distance the robot will travel. The robot starts at the R
waypoint. It can only move forwards, and a move forward one step causes the
robot to move forward by one step in the sequence R, O, Y, G, B, V. When the
robot reaches the end of the sequence, it returns to R. Each character in the
program indicates the next waypoint to which the robot must travel. If the robot
is already at a waypoint and the program says it must go to a waypoint of the
same colour, it must go to the next waypoint of the same colour, it can't just
stay where it is.

We can represent the waypoint the robot's currently at by an integer c in the 
inclusive range 0 to 5. Given a target waypoint t, the distance the robot needs
to travel to get to is given by

     ...,
  2  if c = t + 2,
  1  if c = t + 1,
  6  if c = t,
  5  if c = t - 1,
  4  if c = t - 2,
     ...,

Or more succinctly, d = [(c - t - 1) % 6] + 1. The total distance travelled is
thus

d = sum_t ([(d_t - 1) % 6] + 1)

where the d_t's are the differences between successive targets. */

#include <stdlib.h>
#include <stdio.h>
#include "aoc.h"

int parse_waypoint(char waypoint) {
    switch (waypoint) {
        case 'r': return 0;
        case 'o': return 1;
        case 'y': return 2;
        case 'g': return 3;
        case 'b': return 4;
        case 'v': return 5;
    }

    printf("Invalid waypoint '%c'\n", waypoint);
    exit(EXIT_FAILURE);
}

char *p1(FILE *input) {
    int ans = 0;
    int cur = 0;
    char nxt_c;

    while ((nxt_c = getc(input)) != '\n') {
        int nxt = parse_waypoint(nxt_c);
        int d = nxt > cur ? nxt - cur : 6 - (cur - nxt);
        ans += d;
        cur = (cur + d) % 6;
    }

    char *ans_s = malloc(16);
    if (ans_s == NULL) die("Failed to allocate space for answer string");

    if (snprintf(ans_s, 16, "%d", ans) >= 16)
        die("Not enough space allocated for answer string");

    return ans_s;
}

int main(int argc, char **argv) { 
    return aoc_main(argc, argv, p1, NULL);
}