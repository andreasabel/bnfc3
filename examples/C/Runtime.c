#include <stdio.h>

char buf[128];



void printError()
{
  printf("Program called error!");
  exit(-1);
}

int readInt()
{
  for(;;) {
    int v;
    fgets(buf,sizeof(buf),stdin);
    if(1 == sscanf(buf,"%d",&v))
      return v;
    else {
      if(strlen(buf) > 0 && buf[strlen(buf)-1] == '\n')
	buf[strlen(buf)-1] = 0;
      printf("\"%s\" is not an int, try again:",buf);
    }
  }
}

