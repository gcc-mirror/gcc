// { dg-do compile }
// { dg-options "-gcodeview" }

// get_type_num_struct must return a forward reference when the member
// function f asks for its unnamed class while the class is still being built.

struct S
{
  struct
  {
    void f () {}
  } a;
} s;
