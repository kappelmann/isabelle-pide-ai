/*  Title:      Tool_Extensions/src/sledgehammer_tool.scala
    Author:     Kevin Kappelmann
*/

package isabelle.pide.ai.extensions

import isabelle._
import isabelle.pide.ai._

class Sledgehammer_Tool extends PIDE_AI_Tool("sledgehammer") with PIDE_AI_Tool.Read_Only {
  def description: String =
    "Run sledgehammer at a cursor without file modification. " +
    "Place cursor at command producing the goal (e.g. lemma, not sorry). " +
    PIDE_AI_Tool_Schema.implicit_load_files

  val line_arg = JSON_Schema.Arg.required(
    "line", "", JSON_Schema.Format.int(minimum = Some(1)))
  val line_prefix_arg = JSON_Schema.Arg.optional(
    "line_prefix", "Place cursor on its last character. Default: whole line.",
    JSON_Schema.Format.string)
  val provers_arg = JSON_Schema.Arg.optional(
    "provers",
    "Space-separated provers to run. Empty for Sledgehammer's default provers. " +
    "Default: sledgehammer_provers option.",
    JSON_Schema.Format.string)
  val isar_proofs_arg = JSON_Schema.Arg.default(
    "isar_proofs", "Also generate structured Isar proofs.", JSON_Schema.Format.bool, false)
  val try0_arg = JSON_Schema.Arg.default(
    "try0", "Try integrated provers with found facts before external ones.",
    JSON_Schema.Format.bool, true)
  val proofs_limit_arg = JSON_Schema.Arg.default(
    "proofs_limit", "Distinct proofs to be found.", JSON_Schema.Format.int(minimum = Some(1)), 1)
  val timeout_option = "pide_ai_sledgehammer_timeout"
  val timeout_arg = JSON_Schema.Arg.optional("timeout_ms",
    s"Max. wait after sync. 0 = no limit. Default: $timeout_option.",
    PIDE_AI_Tool_Schema.ms_format(0))

  def input_schema: JSON.Object.T = JSON_Schema.object_schema(
    List(PIDE_AI_Tool_Schema.running_session_arg, PIDE_AI_Tool_Schema.node_arg,
      line_arg, line_prefix_arg, provers_arg, isar_proofs_arg, try0_arg,
      proofs_limit_arg, timeout_arg, PIDE_AI_Tool_Schema.disk_sync_arg,
      PIDE_AI_Tool_Schema.await_stable_timeout_arg))

  private def caret_offset(
    source: String,
    line: Int,
    line_prefix: Option[String]
  ): Text.Offset = {
    val doc = Line.Document(source)
    val range = PIDE_AI_Util.check_text_range(doc, line, Some(line))
    val text = range.substring(source).stripLineEnd
    val prefix = line_prefix.getOrElse(text)
    if (!text.startsWith(prefix))
      error(s"Line $line does not start with ${quote(prefix)}. Actual line: ${quote(text)}")
    range.start + ((prefix.length - 1) max 0)
  }

  private def proofs(output: Editor.Output, unicode_symbols: Boolean): List[String] =
    PIDE_AI_Message.sendbacks(output.messages, unicode_symbols).distinct

  def handle(
    server: PIDE_AI_Server,
    args: JSON.Object.T,
    progress: PIDE_AI_Progress,
    context: PIDE_AI_Client_Context
  ): PIDE_AI_Tool_Result =
    PIDE_AI_Tool_Result.result {
      val cwd = context.cwd
      val session = PIDE_AI_Tool_Util.running_session_param(server.sessions, args)
      val node_name = PIDE_AI_Tool_Util.node_param(session, args, cwd)
      val snapshot = PIDE_AI_Tool_Util.await_stable_timeout_error(None) {
        PIDE_AI_Tool_Util.sync_load_missing_stable_node_snapshot(session, node_name,
          PIDE_AI_Tool_Schema.disk_sync_arg.get(args),
          PIDE_AI_Tool_Util.await_stable_timeout_param(session, args), progress, cwd)
      }
      val line = line_arg.get(args)
      val command = PIDE_AI_Queries.query_command_at(session, snapshot,
        caret_offset(snapshot.node.source, line,
          line_prefix_arg.get(args).map(session.resources.pide_text(node_name.path, _))), cwd)
      val provers = provers_arg.get(args).getOrElse(
        session.session_options.string("sledgehammer_provers"))
      val query_args = List(provers,
        Value.Boolean(isar_proofs_arg.get(args)), Value.Boolean(try0_arg.get(args)))
      val proofs_limit = proofs_limit_arg.get(args)
      val unicode_symbols = session.resources.unicode_symbols
      val timeout = Some(timeout_arg.get(args)
        .getOrElse(session.session_options.seconds(timeout_option))).filter(_ > Time.zero)
      val start = Time.now()
      val (stop_reason, results) = new PIDE_AI_Queries(session,
        List(PIDE_AI_Queries.Query(command, "sledgehammer", query_args)), progress, cwd)
        .run(timeout, stop_if = _.forall((_, output) =>
          proofs(output, unicode_symbols).length >= proofs_limit))
      val result = results.head
      result.status match {
        case PIDE_AI_Queries.Query_Status.gone =>
          error("The command of the sledgehammer query in " +
            quote(session.resources.print_node_name(command.node_name, cwd)) + " is gone")
        case PIDE_AI_Queries.Query_Status.error(message) => error("Query error: " + message)
        case _ =>
      }
      JSON_Object("status" -> stop_reason.toString, "query_ms" -> (Time.now() - start).ms) ++
      result.json(PIDE_AI_Message.Kind.values.toList, unicode_symbols, cwd) ++
      JSON.optional("proofs" -> proper_list(proofs(result.output, unicode_symbols)))
    }
}

class Sledgehammer_Tools extends PIDE_AI_Tools(new Sledgehammer_Tool)
