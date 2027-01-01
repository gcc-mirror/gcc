/* Andes Vector Extension intrinsics include file.
   Copyright (C) 2025-2027 Free Software Foundation, Inc.

   This file is part of GCC.

   GCC is free software; you can redistribute it and/or modify it
   under the terms of the GNU General Public License as published
   by the Free Software Foundation; either version 3, or (at your
   option) any later version.

   GCC is distributed in the hope that it will be useful, but WITHOUT
   ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
   or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public
   License for more details.

   Under Section 7 of GPL version 3, you are granted additional
   permissions described in the GCC Runtime Library Exception, version
   3.1, as published by the Free Software Foundation.

   You should have received a copy of the GNU General Public License and
   a copy of the GCC Runtime Library Exception along with this program;
   see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see
   <http://www.gnu.org/licenses/>.  */

#ifndef __ANDES_VECTOR_H
#define __ANDES_VECTOR_H

#define __riscv_intrinsic_xandesvbfhcvt 1
#define __riscv_intrinsic_xandesvdot 1
#define __riscv_intrinsic_xandesvpackfph 1
#define __riscv_intrinsic_xandesvsintload 1

/* TODO: This should have a separate pragma to include only the Andes
	 vector intrinsics.  For now, we are including riscv_vector.h.  */
#include <riscv_vector.h>

#endif // __ANDES_VECTOR_H
