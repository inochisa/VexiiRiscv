package vexiiriscv.test

import org.scalatest.funsuite.AnyFunSuite
import rvls.spinal.DummyBackend

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer

class PteCasTraceBackendTester extends AnyFunSuite {
  import VexiiRiscvProbe.{PteCasTraceEvent, broadcastPteCas}

  private case class RecordedCas(hartId: Int, sourceId: Int, attemptId: Long,
                                 observedCycle: Long, address: Long,
                                 lengthBytes: Int, expected: Long,
                                 desired: Long, observed: Long,
                                 error: Boolean, updated: Boolean)

  private class RecordingBackend extends DummyBackend {
    val events = ArrayBuffer[RecordedCas]()

    override def mmuPteCas(hartId: Int, sourceId: Int, attemptId: Long,
                           observedCycle: Long, address: Long, lengthBytes: Int,
                           expected: Long, desired: Long, observed: Long,
                           error: Boolean, updated: Boolean): Unit = {
      events += RecordedCas(hartId, sourceId, attemptId, observedCycle,
                            address, lengthBytes, expected, desired, observed,
                            error, updated)
    }
  }

  test("one PTE CAS event allocates one attempt shared by both trace backends") {
    val first = new RecordingBackend
    val second = new RecordingBackend
    val attemptIds = mutable.Map[(Int, Int), Long]().withDefaultValue(0L)

    def emit(event: PteCasTraceEvent, reversed: Boolean = false): Unit = {
      val key = event.hartId -> event.sourceId
      val backends = if (reversed) Seq(second, first) else Seq(first, second)
      broadcastPteCas(backends, () => {
        val next = attemptIds(key) + 1
        attemptIds(key) = next
        next
      }, event)
      assert(first.events.last == second.events.last)
    }

    val firstEvent = PteCasTraceEvent(3, 2, 100, 0x80001000L, 8,
                                     0x17, 0x57, 0x17, error = false, updated = true)
    emit(firstEvent)
    assert(attemptIds(3 -> 2) == 1L)
    assert(first.events.last == RecordedCas(3, 2, 1, 100, 0x80001000L,
                                            8, 0x17, 0x57, 0x17,
                                            error = false, updated = true))

    emit(firstEvent.copy(observedCycle = 101, observed = 0xd7,
                         updated = false), reversed = true)
    assert(attemptIds(3 -> 2) == 2L)
    assert(first.events.last.attemptId == 2L)

    emit(firstEvent.copy(hartId = 1, observedCycle = 102))
    emit(firstEvent.copy(sourceId = 4, observedCycle = 103))
    assert(attemptIds(1 -> 2) == 1L)
    assert(attemptIds(3 -> 4) == 1L)
    assert(first.events.size == 4)
    assert(second.events.size == 4)
  }
}
