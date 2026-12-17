/*  Title:      AI/src/PIDE/pide_ai_queries.scala
    Author:     Kevin Kappelmann
*/

package isabelle.pide.ai

import isabelle._

object PIDE_AI_Queries {
  sealed case class Query(command: Command, operation: String, args: List[String])

  enum Stop_Reason { case finished, stopped, timeout }

  enum Query_Status {
    case finished, unfinished, gone
    case error(message: String)
  }

  sealed case class Result(query: Query, status: Query_Status, output: Editor.Output) {
    def messages: List[PIDE_AI_Message] = {
      val ranges =
        output.snapshot.command_start(query.command).map(query.command.range + _).toList
      output.messages.flatMap(elem =>
        PIDE_AI_Message.Kind.of(elem).map(kind =>
          PIDE_AI_Message(kind, elem, ranges, output.snapshot, Some(query.command))))
    }

    def json(
      kinds: List[PIDE_AI_Message.Kind],
      unicode_symbols: Boolean,
      cwd: Option[Path]
    ): JSON.Object.T =
      JSON_Object.flatten(
        PIDE_AI_Message.Messages.json(messages.groupBy(_.kind), kinds, unicode_symbols, cwd))
  }

  def query_command_at(
    session: PIDE_AI_Session,
    snapshot: Document.Snapshot,
    offset: Text.Offset,
    cwd: Option[Path]
  ): Command = {
    def node = quote(session.resources.print_node_name(snapshot.node_name, cwd))
    if (!session.resources.is_loaded_dynamic_node(snapshot.version.nodes, snapshot.node_name))
      error(s"Cannot query $node: not a dynamic node")
    snapshot.current_command(snapshot.node_name, offset).getOrElse(
      error(s"No command at the position of $node"))
  }
}

class PIDE_AI_Queries(
  session: PIDE_AI_Session,
  queries: List[PIDE_AI_Queries.Query],
  progress: PIDE_AI_Progress,
  cwd: Option[Path]
) {
  private val editor = session.editor(progress)

  private class Query_Instance(val query: PIDE_AI_Queries.Query) {
    private val operation_status = Synchronized(Query_Operation.Status.waiting)
    val output = Synchronized(Editor.Output.init)
    private val operation = new Query_Operation(editor, query.command, query.operation,
      st => { operation_status.change(_ => st); progress.echo(s"${query.operation} $st") },
      out =>
        for {
          msg <- output.change_result(old => (out.messages.diff(old.messages), out))
          kind <- PIDE_AI_Message.Kind.of(msg)
        } {
          val text = PIDE_AI_Message(kind, msg, Nil, out.snapshot, Some(query.command))
            .text(session.resources.unicode_symbols, cwd)
          kind match {
            case PIDE_AI_Message.Kind.error => progress.echo_error_message(text)
            case PIDE_AI_Message.Kind.warning => progress.echo_warning(text)
            case _ => progress.echo(text)
          }
        })

    def status(snapshot: Document.Snapshot): PIDE_AI_Queries.Query_Status =
      if (!PIDE_AI_Document_Command.snapshot_contains(snapshot, query.command))
        PIDE_AI_Queries.Query_Status.gone
      else {
        val print_function = quote(query.operation + "_query")
        snapshot.command_results(query.command).iterator.map(_._2).filter(Protocol.is_error)
          .map(XML.content).find(_.contains(print_function)) match {
          case Some(message) => PIDE_AI_Queries.Query_Status.error(message)
          case None =>
            if (operation_status.value == Query_Operation.Status.finished)
              PIDE_AI_Queries.Query_Status.finished
            else PIDE_AI_Queries.Query_Status.unfinished
        }
      }

    def start(): Unit = {
      operation.activate()
      operation.apply_query(query.args)
    }

    def stop(): Unit = {
      if (operation_status.value != Query_Operation.Status.finished)
        Exn.capture(operation.cancel_query())
      operation.deactivate()
    }

    def result(snapshot: Document.Snapshot): PIDE_AI_Queries.Result =
      PIDE_AI_Queries.Result(query, status(snapshot), output.value)
  }

  private val instances = queries.map(new Query_Instance(_))

  def start(): Future[Unit] = {
    editor.send_wait_dispatcher { instances.foreach(_.start()) }
    editor.flush_overlays()
  }

  def await(
    inserted: Future[Unit],
    timeout: Option[Time] = None,
    stop_if: List[(PIDE_AI_Queries.Query, Editor.Output)] => Boolean = _ => false
  ): PIDE_AI_Queries.Stop_Reason = {
    val start = Time.now()
    val awaited = commas(queries.groupBy(_.operation).toList.sortBy(_._1).map((name, queries) =>
      s"${queries.length}x $name"))
    session.await_while_ready(progress,
      elapsed => "Awaiting " + awaited + " " + PIDE_AI_Progress.elapsed_text(elapsed),
      session.poll_delay, session.progress_delay) {
      inserted.peek.foreach(Exn.release)
      val snapshot = session.snapshot()
      if (instances.forall(_.status(snapshot) != PIDE_AI_Queries.Query_Status.unfinished))
        Some(PIDE_AI_Queries.Stop_Reason.finished)
      else if (stop_if(instances.map(instance => (instance.query, instance.output.value))))
        Some(PIDE_AI_Queries.Stop_Reason.stopped)
      else if (timeout.exists(Time.now() - start > _))
        Some(PIDE_AI_Queries.Stop_Reason.timeout)
      else None
    }
  }

  def stop(): Future[Unit] = {
    val stopped = Exn.capture { editor.send_wait_dispatcher { instances.foreach(_.stop()) } }
    val flushed = editor.flush_overlays()
    Exn.release(stopped)
    flushed
  }

  def results: List[PIDE_AI_Queries.Result] = {
    val snapshot = session.snapshot()
    instances.map(_.result(snapshot))
  }

  def run(
    timeout: Option[Time] = None,
    stop_if: List[(PIDE_AI_Queries.Query, Editor.Output)] => Boolean = _ => false
  ): (PIDE_AI_Queries.Stop_Reason, List[PIDE_AI_Queries.Result]) =
    try { val inserted = start(); (await(inserted, timeout, stop_if), results) }
    finally stop()
}
