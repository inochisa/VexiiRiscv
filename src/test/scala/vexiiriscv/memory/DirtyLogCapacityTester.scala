package vexiiriscv.memory

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._

class DirtyLogCapacityTester extends AnyFunSuite {
  private class CapacityDut extends Component {
    val io = new Bundle {
      val size = in UInt (4 bits)
      val counter = in UInt (20 bits)
      val capacityRv32 = out UInt (20 bits)
      val capacityRv64 = out UInt (20 bits)
      val fullRv32 = out Bool ()
      val fullRv64 = out Bool ()
    }

    io.capacityRv32 := DefaultPteUpdateLog.capacityEntries(io.size, 4)
    io.capacityRv64 := DefaultPteUpdateLog.capacityEntries(io.size, 8)
    io.fullRv32 := io.counter >= io.capacityRv32
    io.fullRv64 := io.counter >= io.capacityRv64
  }

  test("SHDLT capacity and full boundary cover every legal SIZE") {
    SimConfig.compile(new CapacityDut).doSim { dut =>
      for (size <- 0 to 9) {
        val expectedRv32 = BigInt(1) << (size + 10)
        val expectedRv64 = BigInt(1) << (size + 9)

        dut.io.size #= size
        dut.io.counter #= 0
        sleep(1)
        assert(dut.io.capacityRv32.toBigInt == expectedRv32)
        assert(dut.io.capacityRv64.toBigInt == expectedRv64)

        dut.io.counter #= expectedRv32 - 1
        sleep(1)
        assert(!dut.io.fullRv32.toBoolean)
        dut.io.counter #= expectedRv32
        sleep(1)
        assert(dut.io.fullRv32.toBoolean)

        dut.io.counter #= expectedRv64 - 1
        sleep(1)
        assert(!dut.io.fullRv64.toBoolean)
        dut.io.counter #= expectedRv64
        sleep(1)
        assert(dut.io.fullRv64.toBoolean)

        dut.io.counter #= 0xfffff
        sleep(1)
        assert(dut.io.fullRv32.toBoolean)
        assert(dut.io.fullRv64.toBoolean)
      }
    }
  }
}
