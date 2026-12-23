package riscv.cpu.ooo

import riscv.cpu._

class OutOfOrderCpu(resetVector: BigInt, config: OooConfig) extends Core(fetchWords = 4, retireWidth = 4)
