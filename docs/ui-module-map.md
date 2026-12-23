# UI Feature to Module Map

This table maps visible UI affordances in Hazel to the modules that render and
update them. It complements [ui-architecture.md](ui-architecture.md). Paths are
relative to the repository root; check them against the running app when the UI
changes.

| UI feature | Rendering / view | State / update |
| --- | --- | --- |
| Page shell, top bar, mode switching | `src/web/app/Page.re`, `src/web/view/EditorModeView.re`, `src/web/view/NutMenu.re` | `src/web/app/Page.re` |
| Scratch mode | `src/web/view/ScratchMode.re` | `src/web/view/ScratchMode.re` |
| Code exercise mode | `src/web/view/CodeExerciseMode.re` | `src/web/view/CodeExerciseMode.re` |
| Tutorial mode | `src/web/view/TutorialMode.re` | `src/web/view/TutorialMode.re` |
| Theorem exercise mode | `src/web/view/TheoremExerciseMode.re` | `src/web/view/TheoremExerciseMode.re` |
| Derivation exercise mode | `src/web/view/DerivationExerciseMode.re` | `src/web/view/DerivationExerciseMode.re` |
| Code editor input and rendering | `src/web/app/editors/code/CodeEditable.re`, `src/web/app/editors/code/Code.re`, `src/web/app/editors/code/CodeWithStatics.re` | `src/web/app/editors/code/CodeEditable.re`, `src/web/app/editors/code/Code.re` |
| Code editor context menu | `src/web/app/editors/code/ContextMenu.re` | `src/web/app/editors/code/ContextMenu.re` |
| Editor decorations (carets, holes, highlights) | `src/web/app/editors/decoration/` | `src/web/app/editors/decoration/` |
| Evaluation results | `src/web/app/editors/result/EvalResult.re` | `src/web/app/editors/result/EvalResult.re` |
| Stepper | `src/web/app/editors/result/StepperEditor.re`, `src/web/view/StepperView.re` | `src/web/app/editors/result/StepperEditor.re` |
| Cursor inspector | `src/web/app/inspector/CursorInspector.re` | `src/web/app/inspector/CursorInspector.re`, `src/web/app/Page.re` |
| Context inspector | `src/web/view/ContextInspector.re` | `src/web/view/ContextInspector.re`, `src/web/app/Page.re`, `src/web/Settings.re` |
| Sidebar | `src/web/app/sidebar/Sidebar.re` | `src/web/app/sidebar/Sidebar.re`, `src/web/app/sidebar/SidebarModel.re` |
| Sidebar panels (problems, settings, debug) | `src/web/app/sidebar/ProblemSidebar.re`, `src/web/app/sidebar/SettingsPanel.re`, `src/web/app/sidebar/DebugSidebar.re` | `src/web/app/sidebar/` |
| Explain This panel | `src/web/app/explainthis/ExplainThis.re`, `src/web/app/explainthis/ExplainThisForm.re` | `src/web/app/explainthis/ExplainThisModel.re`, `src/web/app/explainthis/ExplainThisUpdate.re` |
| Probes | `src/web/app/probesystem/ProbeControls.re`, `src/web/app/probesystem/ProbeSidebar.re` | `src/web/app/probesystem/` |
| Projectors (rich values in the editor) | `src/web/app/common/ProjectorView.re`, `src/haz3lcore/projectors/implementations/` | `src/haz3lcore/projectors/implementations/` |
| Keyboard shortcuts | `src/web/Keyboard.re` | `src/web/Keyboard.re`, `src/web/app/input/ShortcutAction.re` |
| Contextual actions | `src/web/app/input/ContextualAction.re` | `src/web/app/input/ContextualAction.re` |
| Command palette | `src/web/NinjaKeys.re` | `src/web/NinjaKeys.re` |
| Settings modal | `src/web/app/editors/SettingsModal.re` | `src/web/Settings.re` |
| AI assistant | `src/web/view/agentView/AgentView.re`, `src/web/view/agentView/ChatView.re`, `src/web/view/agentView/WorkbenchView.re` | `src/web/view/agentView/`, `src/web/view/agentCore/AgentModel.re`, `src/web/view/agentCore/AgentUpdate.re` |
