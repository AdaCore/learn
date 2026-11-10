.. code:: c project=Selected main=main.c no_button
   :class: c-nocheck

   !values.h
   #define VALUE 0

.. code:: c project=Selected main=main.c run_button

   !main.c
   #include "values.h"
   int main(void) { return VALUE == 1 ? 0 : 1; }

.. code:: c project=Selected main=main.c no_button
   :class: c-nocheck

   !values.h
   #define VALUE 1

.. code:: c project=Selected main=main.c run_button

   !main.c
   #include "values.h"
   int main(void) { return VALUE == 1 ? 0 : 1; }

Explanation.
