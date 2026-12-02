#include <stdio.h>
#include <stdlib.h>

int comp(const void *a, const void *b) {
    int x = *(const int *)a;
    int y = *(const int *)b;

    if (x < y)
        return -1;
    if (x > y)
        return 1;
    return 0;
}

void main() {

  int input[3000];

  int i = 0;
  int scanres = 0;
  scanres = scanf("%d ", &input[i]);

  while(scanres > 0) {
    i++;
    scanres = scanf("%d ", &input[i]);
  }

  int arr_len = i+1;

  int bins[1000];
  
  for(i=0; i<arr_len; i++) {
    bins[input[i]]++;
  }
  
  int highest = 0;

  for(i=0; i<1000; i++) {
    if (bins[i] > bins[highest]) highest = i; 
  }

  bins[highest] = 0;
  
  int second_highest = 0;

  for(i=0; i<1000; i++) {
    if (bins[i] > bins[second_highest]) second_highest = i; 
  }

  bins[second_highest] = 0;
  
  int third_highest = 0;

  for(i=0; i<1000; i++) {
    if (bins[i] > bins[third_highest]) third_highest = i; 
  }

  bins[third_highest] = 0;
  
  printf("Top 3 highest: %d, %d, %d\n", highest, second_highest, third_highest);
  
  printf("Product of 3 highest: %d\n", highest * second_highest * third_highest);

}
