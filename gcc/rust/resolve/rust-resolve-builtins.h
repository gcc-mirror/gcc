// Copyright (C) 2025-2027 Free Software Foundation, Inc.

// This file is part of GCC.

// GCC is free software; you can redistribute it and/or modify it under
// the terms of the GNU General Public License as published by the Free
// Software Foundation; either version 3, or (at your option) any later
// version.

// GCC is distributed in the hope that it will be useful, but WITHOUT ANY
// WARRANTY; without even the implied warranty of MERCHANTABILITY or
// FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
// for more details.

// You should have received a copy of the GNU General Public License
// along with GCC; see the file COPYING3.  If not see
// <http://www.gnu.org/licenses/>.

#ifndef RUST_RESOLVE_BUILTINS_H
#define RUST_RESOLVE_BUILTINS_H

#include "optional.h"
#include "rust-ast.h"

namespace Rust {
namespace Resolver2_0 {

// forward declare
class NameResolutionContext;

namespace Builtins {

void setup_lang_prelude (NameResolutionContext &ctx);
void setup_type_ctx ();

// Return the NodeId associated with a builtin type name if it exists
tl::optional<NodeId> find_builtin_node_id (const std::string &name);

} // namespace Builtins
} // namespace Resolver2_0
} // namespace Rust

#endif // RUST_RESOLVE_BUILTINS_H
