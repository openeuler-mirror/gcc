# GCC for openEuler

The GCC for openEuler compiler is a high-performance compiler based on the open source GCC. GCC for openEuler works with Kunpeng chip to fully utilize the performance of the chip through compiler technology and improve the performance experience of the workload on the Kunpeng hardware platform. In addition to supporting open source GCC general functions, GCC for openEuler mainly enhances the following three aspects.

- Richer compilation algorithms: Provide a wealth of optimization algorithms, such as memory layout optimization, structure split optimization, automatic vectorization, etc., which greatly improve the throughput of instructions and data.
- More flexible instruction pipeline: Adapt to the instruction pipeline of the Kunpeng platform, and give full play to the powerful performance of Kunpeng architecture.
- More efficient operation library: Deeply optimize the mathematical library algorithm, provide a rich vector mathematical function interface, greatly improve the efficiency of mathematical calculations.

The binary can be downloaded from [here](https://www.hikunpeng.com/developer/devkit/compiler/gcc).

For the user guide and new features, see [Wiki](https://www.hikunpeng.com/document/detail/en/kunpengdevps/compiler/ug-hgcc/kunpenghgcc_06_0001.html) for details.

## Version planning

GCC for openEuler releases a new version every two years, and chooses the version after x.2.y.

### LTO compatibility in GCC 12.3.1

This branch changes the LTO bytecode format from 12.0 to 12.1 and then to
12.2. An LTO link cannot mix these formats, even when the new optimizations
are disabled.
When upgrading or downgrading, use the target compiler to rebuild all
objects and archive members participating in LTO, including those built
with `-ffat-lto-objects`. This change does not affect non-LTO objects.

## Platform support

GCC for openEuler currently supports `Linux/AArch64` and `Linux/x86` platforms.

## License

GCC for openEuler uses the GPLv3 License, please see [License](https://gitee.com/openeuler/gcc/blob/master/COPYING3).

## How to submit a contribution

We welcome developers to submit contributions. If you find a bug or have some ideas to exchange, welcome [send an email to the dev list](https://www.openeuler.org/zh/community/mailing-list/) Or [submit an issue](https://gitee.com/openeuler/gcc/issues).