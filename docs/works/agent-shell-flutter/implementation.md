# Agent Shell Flutter Implementation Plan

**Goal** Run and verify the Flutter chat through the existing Agent Shell entry points.

**Architecture** A backend buffer owns a typed conversation projection and shared prompt text. Each chat has one presentation buffer with an editable prompt. Each Emacs window displaying that buffer mounts its own Flutter transcript above the prompt. The managed Agent Shell entry uses Flutter on supported graphical frames and a native text buffer on other frames.

**Tech stack** Emacs 32, upstream Agent Shell, ACP, pinned Flutter 3.50.3, Flutter Canvas and EGFX.

**Spec** [Agent Shell Flutter 聊天](README.md)

## Verification sequence

- [x] Exercise transcript projection in ERT. Live chunks preserve message identity and are published on a bounded cadence. Check the native fallback and JSON palette keys.
- [x] Compile the Flutter screen and exercise the real ACP fixture in isolated Cocoa Emacs. Check ordinary launch, streaming, permissions, elicitation, and draft ownership across paired views.
- [ ] Verify physical CJK preedit, candidate anchoring, undo, and clipboard selection. Exercise Portal and recovery after disconnect.
- [ ] Replay long histories under concurrent output and detached scrolling. Verify rich Markdown and tool detail against the existing UI.
- [ ] Measure both renderers with the same event fixture and obtain the visual AGY follow-up. Enable general graphical use when the rollout criteria are met.
- [x] Exercise text fallback and remove the obsolete Agent Shell chat presentation.
