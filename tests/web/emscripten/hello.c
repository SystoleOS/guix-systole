#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

int main(void)
{
  char *text = malloc(32);
  strcpy(text, "hello from C");
  printf("%s, sqrt(2) = %.4f\n", text, sqrt(2.0));
  free(text);
  return 0;
}
