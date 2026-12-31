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

    // Whether a button that stands for a choice is the one chosen.
    val ariaPressed = HtmlAttr("aria-pressed", StringAsIsCodec)

    // A control that does nothing for now, but keeps its place in the order
    // the keyboard visits, which a disabled one loses.
    val ariaDisabled = HtmlAttr("aria-disabled", StringAsIsCodec)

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
        case Cmd.Eval       => "Evaluate"
        case Cmd.Run        => "Run"
        case Cmd.Json       => "JSON"
        case Cmd.Yaml       => "YAML"
        case Cmd.Test       => "Test"
        case Cmd.Inspect(_) => "Inspect"
      }

    def stageName(inspection: Inspection): String =
      inspection match {
        case Inspection.Typed(_)     => "Typed AST"
        case Inspection.Matchless(_) => "Matchless"
        case Inspection.C            => "C"
        case Inspection.Python       => "Python"
      }

    def levelName(level: Inspection.Level): String =
      level match {
        case Inspection.Level.Optimized   => "optimized"
        case Inspection.Level.Unoptimized => "unoptimized"
      }

    // What is shown, for a reader who has not met the stage.
    def stageNote(inspection: Inspection): String =
      inspection match {
        case Inspection.Typed(Inspection.Level.Optimized) =>
          "The package in front after type checking and the optimizing passes: each expression with its type."
        case Inspection.Typed(Inspection.Level.Unoptimized) =>
          "The package in front as the type checker left it: each expression with its type."
        case Inspection.Matchless(Inspection.Level.Optimized) =>
          "The package in front as Matchless, the code the back ends compile: a pattern match is tests and branches."
        case Inspection.Matchless(Inspection.Level.Unoptimized) =>
          "The package in front as Matchless with every optional pass off: the type checker's tree, lowered, with only the cleanup the lowering always does."
        case Inspection.C =>
          "The C program that runs every package's tests, so it needs a package with a test. It holds what the tests use."
        case Inspection.Python =>
          "The Python module of the package in front."
      }

    // A control that opens a prompt which could only be refused is greyed,
    // and says why: `otherwise` is what it says when it can be used.
    def refusal(prompt: Prompt, workspace: Workspace): Option[Update.Refusal] =
      Update.submission(prompt, workspace).left.toOption

    def reason(refused: Option[Update.Refusal], otherwise: String): String =
      refused match {
        case Some(why) => why.message.capitalize
        case None      => otherwise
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
      val keepsBranch = refusal(Prompt.DeleteBranch, workspace)
      val deleteBranch =
        reason(keepsBranch, show"Delete the branch ${workspace.current}")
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
                Action.OpenPrompt(
                  Prompt.RenameBranch(workspace.current.asString)
                )
              )
            )
          ),
          // There is always a branch to work on, so the only one stays.
          button(
            cls := "quiet",
            "Delete",
            disabled := keepsBranch.isDefined,
            title := deleteBranch,
            ariaLabel := deleteBranch,
            onClick := (_ => Some(Action.OpenPrompt(Prompt.DeleteBranch)))
          )
        ),
        div(cls := "spacer"),
        a(
          cls := "guide",
          href := View.languageGuide,
          target := "_blank",
          rel := "noopener",
          "Language guide"
        ),
        div(
          cls := "run-buttons",
          runButton(Cmd.Inspect(state.inspection), "quiet", state),
          runButton(Cmd.Eval, "quiet", state),
          runButton(Cmd.Run, "quiet", state),
          runButton(Cmd.Json, "quiet", state),
          runButton(Cmd.Yaml, "quiet", state),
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
          asking(
            "New package",
            "prompt-new-package",
            "Demo/Util",
            text,
            "Create"
          )
        case Prompt.ForkBranch(text) =>
          asking(
            s"Fork $current as",
            "prompt-fork",
            "branch name",
            text,
            "Fork"
          )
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

    def tabs(workspace: Workspace) = {
      val project = workspace.project
      val keepsPackage =
        refusal(Prompt.DeletePackage(project.active), workspace)
      val deletePackage =
        reason(keepsPackage, show"Delete the package ${project.active}")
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
        // Like a branch's: a project always has a package.
        button(
          cls := "tab remove",
          disabled := keepsPackage.isDefined,
          title := deletePackage,
          ariaLabel := deletePackage,
          "Delete",
          onClick := (_ =>
            Some(Action.OpenPrompt(Prompt.DeletePackage(project.active)))
          )
        )
      )
    }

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
        tabs(state.workspace),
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

    // The stages to choose from, and for a stage that has levels, the
    // levels. Choosing one inspects it; choosing the one shown inspects the
    // package as it is now.
    def inspectBar(shown: Inspection, state: State) = {
      def choice(label: String, of: Inspection.Choice) =
        button(
          cls := (if (of.shown) "choice shown" else "choice"),
          ariaPressed := of.shown.toString,
          // While the compiler is busy a choice asks for a run that is not
          // started. It is not `disabled`, which would take the keyboard
          // away from the choice just made.
          ariaDisabled := busy(state.run).toString,
          label,
          onClick := (_ => Some(Action.Run(Cmd.Inspect(of.inspection))))
        )

      val levels = shown.levelChoices
      div(
        key := "inspect",
        cls := "inspect",
        div(
          cls := "choices",
          role := "group",
          ariaLabel := "Stage of compiling",
          shown.stageChoices.map(of => choice(stageName(of.inspection), of))
        ),
        if (levels.isEmpty) empty
        else
          div(
            cls := "choices",
            role := "group",
            ariaLabel := "Optimizing passes",
            levels.map { case (level, of) => choice(levelName(level), of) }
          ),
        span(cls := "inspect-note", stageNote(shown))
      )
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
                "Evaluate shows the last value in the active tab and its type. " +
                  "JSON and YAML encode that value. Run executes a Main with empty stdin. ",
                a(
                  href := View.runExample,
                  target := "_blank",
                  rel := "noopener",
                  "Try an example with core_alpha."
                ),
                " Test runs every tab's tests. Inspect shows the typed AST, Matchless and Python for the active tab, or the C program for all tests."
              )
            )
          case Run.Running(cmd) =>
            (
              cmdName(cmd),
              "running…",
              "status running",
              div(cls := "output-empty")
            )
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
              // A package with nothing in it has, for one, an empty module.
              if (cmd == Cmd.Run && result.output.isEmpty)
                div(cls := "output-empty", "The program produced no output.")
              else if (result.output.isEmpty)
                div(cls := "output-empty", "The compiler's answer is empty.")
              else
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
        state.run.inspected match {
          case Some(shown) => inspectBar(shown, state)
          case None        => empty
        },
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

object View {

  /** Where the language is taught, for a reader who came to the page first. */
  val languageGuide: String =
    "https://johnynek.github.io/bosatsu/language_guide.html"

  val runExample: String =
    "https://johnynek.github.io/bosatsu/debugging_with_eval.html#run-code-in-the-playground"
}
