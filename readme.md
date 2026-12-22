# CUTE for XSAI

CUTE is the matrix engine in [XSAI](https://github.com/OpenXiangShan/XSAI).
It builds on the CPU-centric and Ultra-utilized Tensor Engine developed by
[OpenCUTE](https://github.com/OpenCUTE).

## Acknowledgments

We thank the authors and contributors of [OpenCUTE/CUTE](https://github.com/OpenCUTE/CUTE)
for the CUTEv2 architecture and Chisel implementation, including the tensor
engine, task controller and data movement logic. We also thank the authors of
[OpenCUTE/cute-fpe](https://github.com/OpenCUTE/cute-fpe) for the mixed-precision
processing element, reference model and verification code.

OpenXiangShan adapted CUTE to the XSAI core and cache interfaces, reworked
scheduling and matrix register storage, and ported the FPE pipeline to Chisel.
The [FPE sources and reference code](cute-fpe/) are maintained here alongside
the matrix engine. [NOTICE](NOTICE) records the contributors and source revisions.

### Original publications

- [CUTE: A scalable CPU-centric and Ultra-utilized Tensor Engine for convolutions](https://www.sciencedirect.com/science/article/pii/S1383762124000432)
- [CUTEv2: Unified and Configurable Matrix Extension for Diverse CPU Architectures with Minimal Design Overhead](https://arxiv.org/abs/2604.11615)

## Licensing

OpenXiangShan's own contributions are licensed under [Mulan PSL v2](LICENSE).
The original OpenCUTE code remains under the [Apache License 2.0](LICENSES/Apache-2.0.txt).
Both licenses apply to files combining those contributions. See [NOTICE](NOTICE)
for file-specific terms and [LICENSES](LICENSES/) for the additional license texts.

When redistributing CUTE, including as part of XSAI or as generated RTL,
include `LICENSE`, `NOTICE` and the applicable texts in `LICENSES/`. Preserve
attribution and license notices and identify changes in modified files.
