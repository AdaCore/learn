!main.c
#include <stdio.h>
#include "values.h"

int main(void)
{
    printf("context-%d\n", VALUE);
    return VALUE == 1 ? 0 : 1;
}
