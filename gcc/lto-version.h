/* GCC's LTO bytecode minor version, shared with the linker plugin.  */

#ifndef GCC_LTO_VERSION_H
#define GCC_LTO_VERSION_H

/* LTO 12.1 adds three bits to each call graph node for immutable value
   specialization.  New optimization flags and parameters also change the
   field layout and explicit mask in cl_optimization_stream_out.  These
   changes apply even when the new optimizations are disabled.  The 12.0
   and 12.1 readers each reject the other's bytecode.  When switching
   versions, rebuild all objects used for LTO, including archive members.

   LTO 12.2 adds -fpreserve-vect-idioms, -ftree-loop-invariant-split and
   its parameters, -flim-after-jam, -fipa-array-load-inline and
   -fchrec-nowrap.  These are optimization options, so they change the
   field layout in cl_optimization_stream_out again.  12.1 and 12.2
   bytecode carry different layouts, and the version check keeps the two
   readers from accepting each other's objects.  */
#define LTO_minor_version 2

#endif /* GCC_LTO_VERSION_H */
