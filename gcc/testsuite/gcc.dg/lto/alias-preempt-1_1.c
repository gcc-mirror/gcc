extern int ext_var;
static int w __attribute__((weakref ("ext_var")));
extern int y __attribute__((weak, alias ("w")));
