package vexiiriscv.tester

import spinal.core.{SpinalConfig, assert}
import spinal.core.sim.{SimCompiled, SpinalSimConfig}
import vexiiriscv.{ParamSimple, VexiiRiscv}

import java.io.{IOException, PrintWriter, BufferedReader, InputStreamReader, OutputStream}
import java.net.{InetSocketAddress, SocketAddress, StandardProtocolFamily, UnixDomainSocketAddress}
import java.nio.channels.{Channels, ServerSocketChannel, SocketChannel}
import java.nio.file.{Files, Paths}
import java.util.{Base64, UUID}
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.UTF_8
import scala.collection.mutable
import scala.util.control.NonFatal
import java.util.concurrent.atomic.AtomicBoolean


class TestBenchServerOptions {
  var environment = "default"
  var address: SocketAddress = new InetSocketAddress("127.0.0.1", 8189)
  def addOptions(parser: scopt.OptionParser[Unit]): Unit = {
    import parser._
    opt[String]("environment-id") action { (value, _) => environment = value }
    opt[String]("host") action { (value, _) =>
      val parts = value.split(":", 2)
      address = new InetSocketAddress(parts(0), if (parts.length == 2) parts(1).toInt else 8189)
    }
    opt[String]("socket") action { (value, _) => address = UnixDomainSocketAddress.of(Paths.get(value).toAbsolutePath.normalize()) }
  }
}

class TestBenchServerSocket(val channel: ServerSocketChannel, val address: SocketAddress) extends AutoCloseable {
  val closed = new AtomicBoolean(false)
  def accept(): SocketChannel = channel.accept()
  def description: String = channel.getLocalAddress match {
    case socket: UnixDomainSocketAddress => s"unix:${socket.getPath}"
    case address => address.toString.stripPrefix("/")
  }
  override def close(): Unit = if (closed.compareAndSet(false, true)) {
    try {
      channel.close()
    } finally {
      TestBenchServerSocket.cleanup(address)
    }
  }
}

object TestBenchServerSocket {
  def open(address: SocketAddress): TestBenchServerSocket = {
    val family = address match {
      case _: InetSocketAddress => StandardProtocolFamily.INET
      case _: UnixDomainSocketAddress => StandardProtocolFamily.UNIX
      case _ => ???
    }
    val channel = ServerSocketChannel.open(family)
    try {
      channel.bind(address)
      new TestBenchServerSocket(channel, address)
    } catch {
      case exception: Exception =>
        channel.close()
        throw exception
    }
  }
  def cleanup(address: SocketAddress): Unit = address match {
    case socket: UnixDomainSocketAddress => Files.deleteIfExists(socket.getPath)
    case _ =>
  }
}

/**
 * So, this is a quite special scala App.
 * It allows to start a VexiiRiscv simulation server for a specific configuration.
 *
 * here is an example how you can start the server and spawn a simulation on it :
 *   sbt "runMain vexiiriscv.tester.TestBenchServer --with-rvm"
 * Then wait for :
 *   [info] [Progress] Verilator compilation started
 *   [info] [Progress] Verilator compilation done in 2591.432 ms
 *   [info] Waiting for connections
 * Then, in another terminal, you can spawn a new simulation via for instance :
 *   Use tools.campaigns.servers from ext/NaxSoftware/benchmarks/dirtygen.
 *   The V1 protocol requires framed requests and explicit terminal responses;
 *   raw command lines through nc are no longer accepted.
 *
 * The advantage of this approach over running the sbt "runMain vexiiriscv.tester.TestBench" is that you can
 * "warm up" a simulator, meaning running the generation and compilation of the hardware, and then invoke the simulations
 * many time on it with close to zero startup time.
 * This was done to run the many embench benchmarks efficiently.
 */
object TestBenchServer extends App{
  val simConfig = SpinalSimConfig()
  simConfig.withFstWave
  simConfig.withTestFolder
  simConfig.withConfig(SpinalConfig())

  val param = new ParamSimple()
  var cpuCount = 1
  val serverOptions = new TestBenchServerOptions()
  assert(new scopt.OptionParser[Unit]("TestBenchServer") {
    help("help").text("prints this usage text")
    opt[Int]("cpu-count") action { (value, _) => cpuCount = value }
    serverOptions.addOptions(this)
    param.addOptions(this)
  }.parse(args, ()).nonEmpty)

  if(cpuCount > 1 && param.lsuL1Enable) param.lsuL1Coherency = true
  val compiled = simConfig.compile(TestBench.makeDut(param, cpuCount))
  val serverSocket = TestBenchServerSocket.open(serverOptions.address)
  Runtime.getRuntime.addShutdownHook(new Thread("testbench-server-cleanup") {
    override def run() = serverSocket.close()
  })
  val service = new TestBenchService(compiled, serverOptions.environment, serverSocket)
  println(s"Waiting for connections on ${serverSocket.description}")
  try while (!serverSocket.closed.get()) {
    val incoming = serverSocket.accept()
    new Thread(() => service.connection(incoming), "testbench-client").start()
  } catch {
    case _: java.nio.channels.AsynchronousCloseException if serverSocket.closed.get() =>
  } finally {
    serverSocket.close()
  }
}

/** V1 tab-delimited control frames; argv and console bytes are base64, never shell text. */
class TestBenchService(compiled: SimCompiled[TestBenchDut], environment: String,
                       listener: TestBenchServerSocket) {
  val instance = UUID.randomUUID().toString
  private var draining = false
  private val active = mutable.Map[String, AtomicBoolean]()
  private val used = mutable.Set[String]()
  private def encode(value: String) = Base64.getEncoder.encodeToString(value.getBytes(UTF_8))
  private def decode(value: String) = new String(Base64.getDecoder.decode(value), UTF_8)
  private def closeIfDrained(): Unit = if(draining && active.isEmpty) listener.close()

  def connection(incoming: SocketChannel): Unit = {
    val out = new PrintWriter(Channels.newOutputStream(incoming), true)
    def frame(fields: String*): Unit = out.synchronized { out.println(fields.mkString("\t")) }
    try {
      val line = new BufferedReader(new InputStreamReader(Channels.newInputStream(incoming), UTF_8)).readLine()
      require(line != null, "missing request")
      val request = line.split("\t", -1)
      require(request.length >= 3 && request(0) == "V1" && decode(request(2)) == environment,
        "protocol/environment mismatch")
      request(1) match {
        case "STATUS" => synchronized {
          frame("STATUS", instance, if(draining) "DRAINING" else "READY", active.size.toString)
        }
        case "STOP" => synchronized {
          draining = true
          frame("DRAINING", instance, active.size.toString)
          closeIfDrained()
        }
        case "CANCEL" => synchronized {
          require(request.length == 4, "missing task id")
          active.get(decode(request(3))).foreach(_.set(true))
          frame("CANCEL_REQUESTED", instance)
        }
        case "RUN" =>
          require(request.length >= 6, "missing run arguments")
          val id = decode(request(3))
          val timeoutNanos = request(4) match {
            case "none" => None
            case value =>
              val seconds = value.toDouble
              require(seconds > 0 && !seconds.isInfinity && !seconds.isNaN, "invalid timeout")
              Some((seconds * 1e9).toLong)
          }
          val cancelled = new AtomicBoolean(false)
          synchronized {
            require(!draining, "server is draining")
            require(!used(id), "task id already used; use a new run id")
            used += id
            active(id) = cancelled
          }
          val started = System.nanoTime()
          val monitor = new Thread(() => {
            try { while(incoming.read(ByteBuffer.allocate(1)) >= 0) {} }
            catch { case _: IOException => }
            cancelled.set(true)
          }, s"disconnect-$id")
          monitor.setDaemon(true)
          monitor.start()
          var result = "FAIL"
          var detail = "Simulation did not return normally"
          val log = new OutputStream {
            override def write(value: Int): Unit = write(Array(value.toByte), 0, 1)
            override def write(bytes: Array[Byte], offset: Int, length: Int): Unit = {
              frame("LOG", Base64.getEncoder.encodeToString(java.util.Arrays.copyOfRange(bytes, offset, offset + length)))
              if(out.checkError()) cancelled.set(true)
            }
          }
          try {
            frame("ACCEPTED", instance, encode(id))
            Console.withOut(log) { Console.withErr(log) {
              val testOptions = new TestOptions()
              require(new scopt.OptionParser[Unit]("VexiiRiscv") {
                testOptions.addOptions(this)
              }.parse(request.drop(5).map(decode), ()).nonEmpty, "invalid TestOptions")
              require(testOptions.getTestName() == id, "task id must equal --name")
              testOptions.test(compiled, Some(() => {
                if(timeoutNanos.exists(System.nanoTime() - started >= _)) cancelled.set(true)
                cancelled.get()
              }))
            }}
            result = "PASS"
            detail = ""
          } catch {
            case NonFatal(error) => result = "FAIL"; detail = error.toString
          } finally {
            if(cancelled.get()) result = "CANCELLED"
            // test() has returned through SimManager cleanup before the terminal frame.
            synchronized {
              active.remove(id)
              frame("DONE", result, encode(detail))
              closeIfDrained()
            }
          }
        case _ => throw new IllegalArgumentException("unknown request")
      }
    } catch {
      case NonFatal(error) => frame("ERROR", encode(error.toString))
    } finally incoming.close()
  }
}
