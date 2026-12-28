package dev.bosatsu.jsui

import cats.syntax.all._
import dev.bosatsu.CompilerBuildInfo
import ff4s.{Dsl, HtmlAttr}
import ff4s.codecs.StringAsIsCodec
import org.scalajs.dom.{
  Event,
  HTMLElement,
  HTMLInputElement,
  HTMLSelectElement,
  HTMLTextAreaElement
}
import State.{Notice, Prompt, Run, Saving}

trait View { dsl: Dsl[State, Action] =>
  def buildInfo: CompilerBuildInfo

  val view = {
    import html._

    // What a control holds, read from the event it sent. An event from
    // anything else has nothing to say.
    def typedInArea(ev: Event): Option[String] =
      ev.target match {
        case area: HTMLTextAreaElement => Some(area.value)
        case _                         => None
      }

    def typedInBox(ev: Event): Option[String] =
      ev.target match {
        case box: HTMLInputElement => Some(box.value)
        case _                     => None
      }

    // The code editor: an element that jsui/editor defines. It shows an
    // editor in place of the text box inside it, and tells that box, which is
    // still the one this page listens to, each change. Where it has not been
    // defined the box is all there is.
    val codeEditor = htmlTag[HTMLElement]("bosatsu-editor", false)

    // What a screen reader calls a control that has no label to be seen.
    val ariaLabel = HtmlAttr("aria-label", StringAsIsCodec)

    def chosen(ev: Event): Option[String] =
      ev.target match {
        case menu: HTMLSelectElement => Some(menu.value)
        case _                       => None
      }

    def busy(run: Run): Boolean =
      run match {
        case Run.Running(_) | Run.Abandoned(_) => true
        case Run.Idle | Run.Finished(_, _, _)  => false
      }

    def cmdName(cmd: Cmd): String =
      cmd match {
        case Cmd.Eval => "Evaluate"
        case Cmd.Test => "Test"
        case Cmd.Show => "Show"
      }

    def runButton(cmd: Cmd, style: String, state: State) =
      button(
        cls := style,
        disabled := busy(state.run),
        cmdName(cmd),
        onClick := (_ => Some(Action.Run(cmd)))
      )

    def topBar(state: State) = {
      val workspace = state.workspace
      headerTag(
        key := "topbar",
        cls := "topbar",
        span(cls := "wordmark", "Bosatsu"),
        span(cls := "wordmark-sub", "playground"),
        div(
          cls := "branch",
          label(
            cls := "branch-label",
            forId := ElementId.BranchSelect.id,
            "branch"
          ),
          select(
            idAttr := ElementId.BranchSelect.id,
            cls := "branch-select",
            onChange := { ev =>
              chosen(ev)
                .flatMap(BranchName.parse(_).toOption)
                .map(Action.SwitchBranch(_))
            },
            workspace.names.toList.map { name =>
              option(
                value := name.asString,
                selected := (name === workspace.current),
                name.asString
              )
            }
          ),
          button(
            cls := "quiet",
            "Fork",
            title := "Copy this branch under a new name",
            onClick := (_ => Some(Action.OpenPrompt(Prompt.ForkBranch(""))))
          ),
          button(
            cls := "quiet",
            "Rename",
            onClick := (_ =>
              Some(
                Action.OpenPrompt(Prompt.RenameBranch(workspace.current.asString))
              )
            )
          ),
          if (workspace.others.isEmpty) empty
          else
            button(
              cls := "quiet",
              "Delete",
              onClick := (_ => Some(Action.OpenPrompt(Prompt.DeleteBranch)))
            )
        ),
        div(cls := "spacer"),
        div(
          cls := "run-buttons",
          runButton(Cmd.Show, "quiet", state),
          runButton(Cmd.Eval, "quiet", state),
          runButton(Cmd.Test, "primary", state)
        )
      )
    }

    def promptBar(state: State) = {
      val refusal =
        Update.submission(state.prompt, state.workspace).left.toOption
      val current = state.workspace.current.asString

      def actions(confirm: String, danger: Boolean) =
        List(
          button(
            cls := (if (danger) "danger" else "primary"),
            disabled := refusal.isDefined,
            confirm,
            onClick := (_ => Some(Action.PromptSubmitted))
          ),
          button(
            cls := "quiet",
            "Cancel",
            onClick := (_ => Some(Action.PromptCancelled))
          )
        )

      def problem(shown: Boolean) =
        refusal.filter(_ => shown) match {
          case Some(why) => span(cls := "prompt-problem", why.message)
          case None      => empty
        }

      // The box is the browser's from the moment it is drawn: the page gives
      // it the text it starts with and hears what is typed, but never writes
      // into it, which could undo a key pressed since. A different question
      // is a different key, so its box is a new one.
      def asking(
          question: String,
          id: String,
          hint: String,
          text: String,
          confirm: String
      ) =
        div(
          key := id,
          cls := "prompt",
          label(forId := ElementId.PromptInput.id, question),
          input(
            idAttr := ElementId.PromptInput.id,
            insertHook := (_ => Action.PromptShown),
            typ := "text",
            placeholder := hint,
            spellCheck := false,
            defaultValue := text,
            onInput := (ev => typedInBox(ev).map(Action.PromptEdited(_))),
            onKeyDown := { ev =>
              ev.key match {
                case "Enter"  => Some(Action.PromptSubmitted)
                case "Escape" => Some(Action.PromptCancelled)
                case _        => None
              }
            }
          ),
          actions(confirm, danger = false),
          // An empty answer is not a mistake yet.
          problem(text.trim.nonEmpty)
        )

      def confirming(question: String, id: String, confirm: String) =
        div(
          key := id,
          cls := "prompt",
          span(question),
          actions(confirm, danger = true),
          problem(true)
        )

      state.prompt match {
        case Prompt.Closed           => empty
        case Prompt.NewPackage(text) =>
          asking("New package", "prompt-new-package", "Demo/Util", text, "Create")
        case Prompt.ForkBranch(text) =>
          asking(s"Fork $current as", "prompt-fork", "branch name", text, "Fork")
        case Prompt.RenameBranch(text) =>
          asking(
            s"Rename $current to",
            "prompt-rename",
            "branch name",
            text,
            "Rename"
          )
        case Prompt.DeleteBranch =>
          confirming(
            s"Delete the branch $current? Its packages are removed from this browser.",
            "prompt-delete-branch",
            "Delete branch"
          )
        case Prompt.DeletePackage(name) =>
          confirming(
            show"Delete the package $name?",
            "prompt-delete-package",
            "Delete package"
          )
      }
    }

    def noticeBar(state: State) =
      state.notice match {
        case None         => empty
        case Some(notice) =>
          val saveAgain =
            (notice, state.saving) match {
              case (Notice.SaveFailed(_), Saving.On | Saving.Owed) =>
                button(
                  cls := "quiet",
                  "Save again",
                  onClick := (_ => Some(Action.SaveAll))
                )
              case _ => empty
            }
          div(
            key := "notice",
            cls := "notice",
            span(notice.message),
            saveAgain,
            button(
              cls := "quiet",
              "Dismiss",
              onClick := (_ => Some(Action.NoticeDismissed))
            )
          )
      }

    def tabs(project: Project) =
      div(
        key := "tabs",
        cls := "tabs",
        role := "tablist",
        project.names.toList.map { name =>
          button(
            cls := (if (name === project.active) "tab active" else "tab"),
            role := "tab",
            name.asString,
            onClick := (_ => Some(Action.SelectPackage(name)))
          )
        },
        button(
          cls := "tab add",
          title := "New package",
          "+",
          onClick := (_ => Some(Action.OpenPrompt(Prompt.NewPackage(""))))
        ),
        div(cls := "spacer"),
        if (project.others.isEmpty) empty
        else
          button(
            cls := "tab remove",
            title := show"Delete the package ${project.active}",
            "Delete",
            onClick := (_ =>
              Some(Action.OpenPrompt(Prompt.DeletePackage(project.active)))
            )
          )
      )

    def mismatchBar(project: Project) =
      project.mismatch match {
        case None           => empty
        case Some(declared) =>
          div(
            key := "mismatch",
            cls := "mismatch",
            span(
              show"The package line says $declared, but this tab is ${project.active}."
            ),
            button(
              cls := "quiet",
              "Rename tab",
              onClick := (_ => Some(Action.RenameToDeclared))
            )
          )
      }

    def editorPane(state: State) = {
      val project = state.workspace.project
      sectionTag(
        key := "editor",
        cls := "pane editor-pane",
        tabs(project),
        mismatchBar(project),
        codeEditor(
          // One editor for each package of each branch, so the text in it is
          // only ever what was typed there: like the prompt's box, its box is
          // given its first text and then left to the browser. A package
          // keeps its undo history and place while it stays in front under
          // one name.
          key := show"${state.workspace.current}:${project.active}",
          textArea(
            cls := "code",
            spellCheck := false,
            autoComplete := "off",
            placeholder := "Type or paste Bosatsu here.",
            ariaLabel := show"Source of package ${project.active}",
            onInput := (ev => typedInArea(ev).map(Action.CodeEntered(_))),
            // The text inside the tag is what the box starts with. The
            // browser stops reading it once the box has been typed in.
            project.activeText
          )
        )
      )
    }

    def styleClass(style: Ansi.Style): String =
      style match {
        case Ansi.Style.Plain => "plain"
        case Ansi.Style.Red   => "red"
        case Ansi.Style.Green => "green"
      }

    def outputPane(state: State) = {
      val (heading, status, statusClass, body) =
        state.run match {
          case Run.Idle =>
            (
              "Output",
              "",
              "status",
              div(
                cls := "output-empty",
                "Test runs every package's tests. Evaluate and Show are about the package in front."
              )
            )
          case Run.Running(cmd) =>
            (cmdName(cmd), "running…", "status running", div(cls := "output-empty"))
          case Run.Abandoned(cmd) =>
            (
              cmdName(cmd),
              "finishing a run from another branch…",
              "status running",
              div(cls := "output-empty")
            )
          case Run.Finished(cmd, result, duration) =>
            val (word, style) =
              result match {
                case Compiler.Result.Succeeded(_) => ("done", "status ok")
                case Compiler.Result.Failed(_)    => ("failed", "status failed")
              }
            (
              cmdName(cmd),
              s"$word in ${duration.toMillis} ms",
              style,
              // What the compiler printed is only ever text in the page.
              pre(
                cls := "output",
                Ansi.parse(result.output).map { segment =>
                  span(cls := styleClass(segment.style), segment.text)
                }
              )
            )
        }

      sectionTag(
        key := "output",
        cls := "pane output-pane",
        div(
          cls := "pane-head",
          span(cls := "pane-title", heading),
          span(cls := statusClass, status)
        ),
        body
      )
    }

    def statusBar(state: State) = {
      val project = state.workspace.project
      val count = project.names.size
      val version = s"Bosatsu ${buildInfo.version}"
      val saving = state.saving match {
        case Saving.On | Saving.Owed => "saves to this browser"
        case Saving.Off              => "not saved"
      }
      footerTag(
        key := "statusbar",
        cls := "statusbar",
        span(
          show"${state.workspace.current} · ${project.active} · " +
            (if (count == 1) "1 package" else s"$count packages") +
            s" · $saving"
        ),
        div(cls := "spacer"),
        buildInfo.gitHeadCommit match {
          case Some(sha) =>
            span(
              version,
              " at ",
              a(
                href := s"https://github.com/johnynek/bosatsu/commit/$sha",
                sha.take(12)
              )
            )
          case None => span(version)
        }
      )
    }

    // The bars come and go: the keys keep the browser's own state for the
    // elements around them, such as the text box's cursor.
    dsl.useState { state =>
      div(
        cls := "app",
        topBar(state),
        promptBar(state),
        noticeBar(state),
        mainTag(
          key := "workbench",
          cls := "workbench",
          editorPane(state),
          outputPane(state)
        ),
        statusBar(state)
      )
    }
  }
}
