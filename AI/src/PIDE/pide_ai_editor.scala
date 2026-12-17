/*  Title:      AI/src/PIDE/pide_ai_editor.scala
    Author:     Kevin Kappelmann
*/

package isabelle.pide.ai

import isabelle._

class PIDE_AI_Editor(val session: PIDE_AI_Session, progress: PIDE_AI_Progress) extends Editor {
  type Context = Command
  type Session = PIDE_AI_Session

  def flush(): Unit = ()
  def invoke(): Unit = ()
  def revoke(): Unit = ()

  def get_models(): Iterable[Document.Model] = Nil

  def current_node(context: Context): Option[Document.Node.Name] = Some(context.node_name)
  def node_snapshot(name: Document.Node.Name): Document.Snapshot = session.node_snapshot(name)
  def current_node_snapshot(context: Context): Option[Document.Snapshot] =
    try { Some(node_snapshot(context.node_name)) } catch { case ERROR(_) => None }
  def current_command(context: Context, snapshot: Document.Snapshot): Option[Command] =
    Option.when(PIDE_AI_Document_Command.snapshot_contains(snapshot, context))(context)

  def output_state(): Boolean = session.session_options.bool("editor_output_state")

  def node_overlays(name: Document.Node.Name): Document.Node.Overlays =
    session.tip_version(progress).nodes(name).perspective.overlays
  private val overlays =
    Synchronized(List.empty[(Document.Node.Name, Document.Node.Overlays => Document.Node.Overlays)])
  def insert_overlay(command: Command, fn: String, args: List[String]): Unit =
    overlays.change(session.insert_overlay_edit(command, fn, args) :: _)
  def remove_overlay(command: Command, fn: String, args: List[String]): Unit =
    overlays.change(session.remove_overlay_edit(command, fn, args) :: _)
  def flush_overlays(): Future[Unit] = {
    val edits = overlays.change_result(edits => (edits.reverse, Nil))
    if (edits.isEmpty) Future.value(())
    else session.edit_overlays(edits, new Unstoppable_Progress(progress))
  }

  def hyperlink_command(
    snapshot: Document.Snapshot,
    id: Document_ID.Generic,
    offset: Symbol.Offset = 0,
    description: String = "",
    focus: Boolean = false
  ): Option[Hyperlink] = None

  def assert_dispatcher[A](body: => A): A = session.assert_dispatcher(body)
  def require_dispatcher[A](body: => A): A = session.require_dispatcher(body)
  def send_dispatcher(body: => Unit): Unit = session.send_dispatcher(body)
  def send_wait_dispatcher(body: => Unit): Unit = session.send_wait_dispatcher(body)
}
