.. code:: c project=Mixed main=main.c no_button
   :class: c-nocheck

   !values.h
   #define VALUE 1

.. code:: c project=Mixed main=main.c prove_button

   !values.h
   #define VALUE 0

.. code:: c project=Mixed main=main.c run_button

   !main.c
   #include <stdio.h>
   #include "values.h"
   int main(void) { puts("later client ran"); return VALUE == 1 ? 0 : 1; }

Explanation.
