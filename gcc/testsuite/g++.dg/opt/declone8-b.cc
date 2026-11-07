// The DESIGNATED EMITTER for declone8.C, as declone6-b.cc is for declone6.C.
// It sees the same `extern template' declaration and overrides it with an
// explicit instantiation definition, so this is the TU that must publish the
// clones -- and, because the cdtors are noclone and thunking is forced, the
// unified body they branch to as well.
#include "declone8.h"

template struct B<int>;			// the override: emit them HERE
