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

void main(){

  color r_color = red;  

  int distance = 0;

  while(true) {
    color cur_color = read_color();
    if(cur_color == done) break;
    distance += color_distance(r_color, cur_color);
    printf("Current distance travelled: %d\n", color_distance(r_color,cur_color));
    r_color = cur_color;    
    /* printf("Total distance travelled: %d\n", distance); */
  }

  printf("Total distance travelled: %d\n", distance);
}
