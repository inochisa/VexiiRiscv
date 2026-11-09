package vexiiriscv.memory

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._

class DirtyLogEntryTester extends AnyFunSuite {
  private class EntryDut extends Component {
    val io = new Bundle {
      val gppn32 = in UInt (20 bits)
      val gppn64 = in UInt (44 bits)
      val level = in UInt (2 bits)
      val entry32 = out Bits (32 bits)
      val entry64 = out Bits (64 bits)
    }
    io.entry32 := DefaultPteUpdateLog.entryData(io.gppn32, io.level, 4).resized
    io.entry64 := DefaultPteUpdateLog.entryData(io.gppn64, io.level, 8).resized
  }

  test("SHDLT entry includes leaf level and page-aligned guest PPN") {
    SimConfig.compile(new EntryDut).doSim { dut =>
      for ((gpa, level, expected) <- Seq(
        (BigInt("201000", 16), 0, BigInt("201000", 16)),
        (BigInt("201000", 16), 1, BigInt("200002", 16)),
        (BigInt("40101000", 16), 2, BigInt("40000004", 16))
      )) {
        dut.io.gppn64 #= gpa >> 12
        dut.io.level #= level
        sleep(1)
        assert(dut.io.entry64.toBigInt == expected)
      }
      for ((gpa, level, expected) <- Seq(
        (BigInt("401000", 16), 0, BigInt("401000", 16)),
        (BigInt("401000", 16), 1, BigInt("400002", 16))
      )) {
        dut.io.gppn32 #= gpa >> 12
        dut.io.level #= level
        sleep(1)
        assert(dut.io.entry32.toBigInt == expected)
      }
    }
  }
}
