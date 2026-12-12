/* GCC's LTO bytecode minor version, shared with the linker plugin.  */

#ifndef GCC_LTO_VERSION_H
#define GCC_LTO_VERSION_H

/* LTO 12.1 adds three bits to each call graph node for immutable value
   specialization.  New optimization flags and parameters also change the
   field layout and explicit mask in cl_optimization_stream_out.  These
   changes apply even when the new optimizations are disabled.  The 12.0
   and 12.1 readers each reject the other's bytecode.  When switching
   versions, rebuild all objects used for LTO, including archive members.  */
#define LTO_minor_version 1

#endif /* GCC_LTO_VERSION_H */
