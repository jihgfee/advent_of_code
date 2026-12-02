#include <stdio.h>
#include <stdlib.h>

enum color {
  red=0, orange=1, yellow=2, green=3, blue=4, violet=5, done
};

typedef enum color color;

int color_distance(color c1, color c2) {
  if(c2 == c1) return 6;
  else if(c2 > c1) return c2 - c1;
  else return (c2+6) - c1;
}

color char_to_color(char c) {
  switch (c) {
    case 'r': return red;
    case 'o': return orange;
    case 'y': return yellow;
    case 'g': return green;
    case 'b': return blue;
    case 'v': return violet;
  }
  return done;
}

color read_color() {
  
  color cur_color = getchar();
  return char_to_color(cur_color);
}

int comp(const void *a, const void *b) {
    int x = *(const color *)a;
    int y = *(const color *)b;

    if(x == red) return -1;
    if(y == red) return 1;

    if (x > y)
        return -1;
    if (x < y)
        return 1;
    return 0;
}

void main(){

  color input[1000];

  int i = 0;

  while(true) {
    color cur_color = read_color();
    if(cur_color == done) break;
    input[i] = cur_color;
    i++;
  }
  
  int arr_len = i;

  qsort(input, arr_len, sizeof(color), comp);
  
  int distance = 0;

  distance += color_distance(red, input[0]);

  for(i = 0; i < arr_len-1; i++) {
    printf("color: %d\n", input[i]);
    distance += color_distance(input[i], input[i+1]);
  }

  printf("Total distance travelled: %d\n", distance);
}
