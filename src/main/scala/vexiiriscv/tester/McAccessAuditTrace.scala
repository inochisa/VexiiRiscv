package vexiiriscv.tester

import java.io.File
import rvls.spinal.{DummyBackend, FileBackend, MmuStorePhysicalState}
import spinal.lib.misc.Elf

/** The MC guest runs at offsets from its copied image; epoch markers run in HS. */
private[tester] class McAccessAuditTrace(file: File, elf: Elf) extends DummyBackend {
  private def address(name: String): Long =
    Option(elf.getELFSymbol("dirtygen_perf_mc_" + name))
      .getOrElse(throw new IllegalArgumentException(s"MC ACCESS trace lacks symbol dirtygen_perf_mc_$name")).st_value

  private val guest = address("guest_start")
  private val start = address("epoch_start")
  private val end = address("epoch_end")
  private val timedStart = address("timed_start") - guest
  private val timedEnd = address("timed_end") - guest
  // Only random guests need direct evidence for every retired target store.
  private val randomStore = Option(elf.getELFSymbol("dirtygen_perf_mc_random_store"))
    .map(_.st_value - guest).getOrElse(-1L)
  private val out = new FileBackend(file)

  override def commit(hartId: Int, pc: Long, instruction: Long): Unit =
    if (pc == start || pc == end || pc == timedStart || pc == timedEnd || pc == randomStore)
      out.commit(hartId, pc, instruction)
  override def trap(hartId: Int, interrupt: Boolean, code: Int): Unit = out.trap(hartId, interrupt, code)
  override def mmuStore(hartId: Int, address: Long, lengthBytes: Int, data: Long, error: Boolean): Unit =
    out.mmuStore(hartId, address, lengthBytes, data, error)
  override def mmuUpdateAccepted(hartId: Int, sourceId: Int, cycle: Long, address: Long, lengthBytes: Int,
                                 expected: Long, data: Long, logger: Boolean, cas: Boolean): Unit =
    out.mmuUpdateAccepted(hartId, sourceId, cycle, address, lengthBytes, expected, data, logger, cas)
  override def mmuUpdateRedo(hartId: Int, sourceId: Int, cycle: Long, cas: Boolean): Unit =
    out.mmuUpdateRedo(hartId, sourceId, cycle, cas)
  override def mmuStorePhysical(hartId: Int, sourceId: Int, attemptId: Long, observedCycle: Long, address: Long,
                                lengthBytes: Int, data: Long, error: Boolean, state: MmuStorePhysicalState.Value): Unit =
    out.mmuStorePhysical(hartId, sourceId, attemptId, observedCycle, address, lengthBytes, data, error, state)
  override def mmuPteCas(hartId: Int, sourceId: Int, attemptId: Long, observedCycle: Long, address: Long,
                         lengthBytes: Int, expected: Long, desired: Long, observed: Long, error: Boolean,
                         updated: Boolean): Unit =
    out.mmuPteCas(hartId, sourceId, attemptId, observedCycle, address, lengthBytes, expected, desired, observed, error, updated)
  override def flush(): Unit = out.flush()
  override def close(): Unit = out.close()
}
