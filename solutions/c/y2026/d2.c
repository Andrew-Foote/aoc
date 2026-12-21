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

Or more succinctly, d = [(c - t - 1) % 6] + 1.

For part 2, we need to reorder the program so that the robot travels as far as
possible. We can observe that the robot travels the furthest when its target is
the same waypoint it's currently on. So we should try to make as many waypoints
in the program as possible have the same waypoint immediately before them.
Given that the robot starts at red, we should put all red waypoints at the
start. Now if all the red waypoints are gone and the robot is at a red waypoint,
the furthest distance it can travel is to the waypoint before red in the
sequence ROYGBV, i.e. V. Similarly for V the furthest distance would be to B,
and so on. Assuming all colours are present in the program, the distance
travelled would then be

6R + 5 + 6(V - 1) + 5 + 6(B - 1) + 5 + 6(G - 1) + 5 + 6(Y - 1) + 5 + 6(O - 1)
= 6(R + O + Y + G + B + V - 5) + 5*5
= 6T - 5

However it is possible that some colours might not be present. If O isn't
present, that adds a 6 and removes a 5 for a net change of 1, making the result 
6T - 4 instead of 6T - 5. If R isn't present, it only removes the 6R term so
doesn't change the overall formula. If V isn't present, the + 5 + 6(V - 1) + 5
bit changes to + 4 +, so it removes two 5s and adds a 6 and 4, for a net change
of 0. The same goes for any other colour.

What if V and B aren't present? Then + 5 + 6(V - 1) + 5 + 6(B - 1) + 5 changes
to + 3, so we're removing three 5s and adding two 6s and a 3, and the net change
is still 0. */

#include <stdbool.h>
#include <stdlib.h>
#include <stdio.h>
#include "util.h"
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

const char *p1(FILE *input) {
    int ans = 0;
    int cur = 0;
    char nxt_c;

    while ((nxt_c = getc(input)) != '\n') {
        int nxt = parse_waypoint(nxt_c);
        int d = nxt > cur ? nxt - cur : 6 - (cur - nxt);
        ans += d;
        cur = (cur + d) % 6;
    }

    return itostr(ans, 16);
}

const char *p2(FILE *input) {
    int length = 0;
    bool o_present = false;
    char nxt_c;

    while ((nxt_c = getc(input)) != '\n') {
        ++length;
        if (nxt_c == 'o') o_present = true;
    }

    int ans = 6 * length - 5 - !o_present;
    return ltostr(ans, 16);
}

int main(int argc, char **argv) { 
    return aoc_main(argc, argv, p1, p2);
}