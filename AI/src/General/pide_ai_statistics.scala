/*  Title:      AI/src/General/pide_ai_statistics.scala
    Author:     Kevin Kappelmann
*/

package isabelle.pide.ai

import isabelle._

import java.lang.management.ManagementFactory
import java.util.concurrent.TimeUnit
import com.sun.management.{GarbageCollectorMXBean, OperatingSystemMXBean}

import scala.collection.immutable.Queue
import scala.jdk.CollectionConverters._

object PIDE_AI_Statistics {
  def rate_samples(options: Options): Int = options.int("pide_ai_statistics_rate_samples")

  def append(
    statistics: Queue[Properties.T],
    props: Properties.T,
    limit: Int
  ): Queue[Properties.T] = {
    val statistics1 = statistics.appended(props)
    if (statistics1.length > limit) statistics1.dequeue._2 else statistics1
  }

  def last_ml_statistics(statistics: List[Properties.T], count: Int): ML_Statistics =
    ML_Statistics(statistics.takeRight(count))

  private def ml_statistics_delta(ml_statistics: ML_Statistics, field: ML_Statistics.Field): Time =
    Time.seconds(ml_statistics.content.last.get(field) - ml_statistics.content.head.get(field))

  private def samples_json(ml_statistics: ML_Statistics): JSON.Object.T =
    JSON_Object("samples" -> ml_statistics.content.length.toLong,
      "duration_ms" -> Time.seconds(ml_statistics.duration).ms)

  private def last_samples_json(
    ml_statistics: ML_Statistics
  )(entries: Time => List[JSON.Object.Entry]): JSON.Object.T = {
    val duration = Time.seconds(ml_statistics.duration)
    JSON.optional("last_samples" -> Option.when(duration.is_relevant)(
      samples_json(ml_statistics) ++ JSON_Object(entries(duration))))
  }

  private def cores(time: Double, duration: Double): Double =
    BigDecimal(time / duration).setScale(1, BigDecimal.RoundingMode.HALF_UP).toDouble

  private def time_entry(key: String, seconds: Option[Double]): Option[JSON.Object.Entry] =
    seconds.map(seconds => key -> Time.seconds(seconds).ms)

  private def space_entry(key: String, bytes: Option[Double]): Option[JSON.Object.Entry] =
    bytes.map(bytes => key -> Space.B(bytes).print)

  private def count_entry(key: String, count: Option[Double]): Option[JSON.Object.Entry] =
    count.map(count => key -> count.toLong)

  val ML_Heap_Used = new ML_Statistics.Field_MiB("size_heap_used", description = "heap used") {
    override val domain: List[String] = List(ML_Statistics.Heap_Size.name,
      ML_Statistics.Heap_Free_Minor.name)
    override def unapply(props: Properties.T): Option[Double] =
      for {
        size <- ML_Statistics.Heap_Size.unapply(props)
        free <- ML_Statistics.Heap_Free_Minor.unapply(props)
      } yield Space.B(size).used(Space.B(free)).B
  }

  // FIXME: Poly/ML 5.9.2 (Isabelle2026) always reports threads_in_ML = 0
  val ML_Threads_Running = new ML_Statistics.Field("threads_running") {
    val waits = List(ML_Statistics.Threads_Wait_Condvar, ML_Statistics.Threads_Wait_IO,
      ML_Statistics.Threads_Wait_Mutex, ML_Statistics.Threads_Wait_Signal)
    override val domain: List[String] = ML_Statistics.Threads_Total.name :: waits.map(_.name)
    override def unapply(props: Properties.T): Option[Double] =
      ML_Statistics.Threads_Total.unapply(props).map(_ - waits.iterator.map(_.get(props)).sum)
  }

  def ml_heap_collected(props: Properties.T): Boolean =
    List(ML_Statistics.GCs_Minor, ML_Statistics.GCs_Major).exists(_.unapply(props).exists(_ > 0))

  private def space_latest_maximum(
    statistics: List[Properties.T],
    key: String,
    field: ML_Statistics.Field
  ): List[Option[JSON.Object.Entry]] =
    List(space_entry(key, statistics.lastOption.flatMap(field.unapply)),
      space_entry(key + "_maximum", statistics.flatMap(field.unapply).maxOption))

  def gc_running_entry(props: Properties.T): Option[JSON.Object.Entry] =
    ML_Statistics.memory_status(props).gc_status.map((phase, progress) =>
      "ml_gc_running" -> JSON_Object.flatten(proper_string(phase).map("phase" -> _),
        Some("percent_done" -> (progress * 100).round)))

  def ml_statistics_json(
    statistics: List[Properties.T],
    last_ml_statistics: ML_Statistics
  ): JSON.Object.T = {
    val latest = statistics.last
    samples_json(ML_Statistics(statistics)) ++
    JSON_Object.flatten(
      space_latest_maximum(statistics.filter(ml_heap_collected), "ml_heap_used_after_gc",
        ML_Heap_Used) :::
      space_latest_maximum(statistics, "ml_heap", ML_Statistics.Heap_Size) :::
      space_latest_maximum(statistics, "ml_code", ML_Statistics.Program_Code) :::
      space_latest_maximum(statistics, "ml_stack", ML_Statistics.Program_Stack) :::
      List(count_entry("ml_tasks_running", ML_Statistics.Tasks_Running.unapply(latest)),
        count_entry("ml_tasks_ready", ML_Statistics.Tasks_Ready.unapply(latest)),
        count_entry("ml_tasks_pending", ML_Statistics.Tasks_Pending.unapply(latest)),
        count_entry("ml_tasks_urgent", ML_Statistics.Tasks_Urgent.unapply(latest)),
        count_entry("ml_workers_active", ML_Statistics.Workers_Active.unapply(latest)),
        count_entry("ml_workers_waiting", ML_Statistics.Workers_Waiting.unapply(latest)),
        count_entry("ml_workers_total", ML_Statistics.Workers_Total.unapply(latest)),
        count_entry("ml_threads_running", ML_Threads_Running.unapply(latest)),
        time_entry("ml_cpu_time_ms", ML_Statistics.Time_CPU.unapply(latest)),
        time_entry("ml_gc_time_ms", ML_Statistics.Time_GC.unapply(latest)),
        gc_running_entry(latest))) ++
    last_samples_json(last_ml_statistics) { duration =>
      val gc = ml_statistics_delta(last_ml_statistics, ML_Statistics.Time_GC)
      val cpu_gc = ml_statistics_delta(last_ml_statistics, ML_Statistics.Time_CPU) + gc
      List("ml_cpu_cores" -> cores(cpu_gc.seconds, duration.seconds),
        "ml_gc_cpu_percent" -> Percentage(gc.ms, cpu_gc.ms).percent)
    }
  }

  private def os_bean(): OperatingSystemMXBean =
    ManagementFactory.getPlatformMXBean(classOf[OperatingSystemMXBean]).nn

  val Java_Time_CPU = new ML_Statistics.Field("java_time_CPU")
  val Java_Time_GC_Pause = new ML_Statistics.Field("java_time_GC_pause")
  val Java_Time_GC_Cycle = new ML_Statistics.Field("java_time_GC_cycle")

  def java_statistics(): Properties.T = {
    val gc_beans = ManagementFactory.getPlatformMXBeans(classOf[GarbageCollectorMXBean]).nn.asScala
    def gc_time(names: String*): String = Value.Double(Time.ms(gc_beans.iterator
      .filter(bean => names.contains(bean.getName)).map(_.getCollectionTime).sum).seconds)
    val cpu_time = TimeUnit.NANOSECONDS.toMillis(os_bean().getProcessCpuTime)
    List(
      ML_Statistics.Now.name -> Value.Double(Time.now().seconds),
      Java_Time_CPU.name -> Value.Double(Time.ms(cpu_time).seconds),
      Java_Time_GC_Pause.name -> gc_time("ZGC Minor Pauses", "ZGC Major Pauses"),
      Java_Time_GC_Cycle.name -> gc_time("ZGC Minor Cycles", "ZGC Major Cycles"))
  }

  def java_heap_collected(props: Properties.T): Boolean =
    ML_Statistics.Java_Heap_Size_Major.unapply(props).exists(_ > 0)

  def java_heap(props: Properties.T, field: ML_Statistics.Field): Option[Double] =
    if (java_heap_collected(props)) field.unapply(props) else None

  def java_statistics_json(last_java_statistics: ML_Statistics): JSON.Object.T = {
    val props = ML_Statistics.jvm_statistics() ::: java_statistics()
    JSON_Object.flatten(
      space_entry("java_heap_used_after_gc", java_heap(props, ML_Statistics.Java_Heap_Used_Major)),
      space_entry("java_heap", java_heap(props, ML_Statistics.Java_Heap_Size_Major)),
      space_entry("java_heap_max", Some(Runtime.getRuntime.nn.maxMemory.toDouble)),
      space_entry("physical_memory", Some(os_bean().getTotalMemorySize.toDouble)),
      count_entry("java_workers_active", ML_Statistics.Java_Workers_Active.unapply(props)),
      count_entry("java_workers_total", ML_Statistics.Java_Workers_Total.unapply(props)),
      count_entry("java_threads_total", ML_Statistics.Java_Threads_Total.unapply(props)),
      time_entry("java_cpu_time_ms", Java_Time_CPU.unapply(props)),
      time_entry("java_gc_pause_time_ms", Java_Time_GC_Pause.unapply(props)),
      time_entry("java_gc_cycle_time_ms", Java_Time_GC_Cycle.unapply(props))) ++
    last_samples_json(last_java_statistics) { duration =>
      val cpu = ml_statistics_delta(last_java_statistics, Java_Time_CPU)
      val gc_pause = ml_statistics_delta(last_java_statistics, Java_Time_GC_Pause)
      val gc_cycle = ml_statistics_delta(last_java_statistics, Java_Time_GC_Cycle)
      List("java_cpu_cores" -> cores(cpu.seconds, duration.seconds),
        "java_gc_pause_percent" -> Percentage(gc_pause.ms, duration.ms).percent,
        "java_gc_cycle_percent" -> Percentage(gc_cycle.ms, duration.ms).percent)
    }
  }
}
