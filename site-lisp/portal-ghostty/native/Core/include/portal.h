/* SPDX-License-Identifier: GPL-3.0-or-later */
/* The platform interface of Portal's Emacs module.

   The C core in native/Core is the module's portable part.  emacs.c
   registers the Lisp interface (docs/adr/0002), converts arguments and
   results, and signals errors.  views.c owns every Portal view's identity
   and lifecycle, input.c decides who gets each key press, terminals.c keeps
   the rules of terminal views, web.c those of web views and the bridge,
   shortcuts.c the system-wide shortcuts,
   status.c where the status panel goes, rex.c the connections to Rex
   servers, and channel.c owns the pipe that carries records to Emacs.
   The platform implements the operations below: the production module links
   the macOS backend, native/Backend.swift, and the core's tests link
   test/portal-fake-backend.c.  Nothing here knows about Emacs values or a UI
   toolkit.

   Every operation is a primitive (docs/adr/0003): something a platform must
   do, which the core cannot build from the others.  Portal's rules stay in
   the core, which the platform tells what happened with the calls at the
   end of this file.

   Threads: the core calls each operation synchronously, on the thread that
   runs the Emacs module call.  A backend may require a particular thread and
   fail otherwise; the macOS backend requires the main thread.  The platform
   calls into the core, below, only on that thread too.

   Borrowed data: a portal_string, and any array argument, belongs to the
   caller and is valid only until the call returns.  A portal_string is UTF-8
   with an explicit length, which may include NUL bytes; it is also
   NUL-terminated.  The callee copies whatever it keeps.

   Owned data: text an operation returns was allocated with malloc, and the
   core frees it.  It is valid UTF-8.  Structured results are JSON.

   Errors: an operation returns true on success.  On failure it returns false
   and sets *error to a message for a Lisp `error' signal, leaving its other
   outputs unset.

   Callbacks: none into Emacs.  Native work that outlives a call uses copies,
   and native notifications reach Emacs as records through the core's pipe, so
   no native code retains an Emacs environment or value.  The platform may
   call the core's functions at the end of this file whenever it runs on the
   module thread, with borrowed arguments, even from inside an operation the
   core called, except where a function says otherwise; they never reach
   Emacs.  The core in turn may call operations from inside those calls: a
   hosted app's link to a local file, for example, first gives Emacs the
   keyboard with portal_view_unfocus. */
#ifndef PORTAL_H
#define PORTAL_H

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

/* Borrowed UTF-8. */
typedef struct portal_string {
    const char *data;
    size_t length;
} portal_string;

/* Owned UTF-8: DATA was allocated with malloc. */
typedef struct portal_text {
    char *data;
    size_t length;
} portal_text;

/* One entry of portal--open's options plist, such as :directory "~/",
   :points 14 or :quick t.  Entries keep the plist's order; a later duplicate
   name wins. */
typedef struct portal_option {
    portal_string name; /* Without the leading colon. */
    bool is_string;
    portal_string string; /* When IS_STRING. */
    bool is_number;
    double number; /* When IS_NUMBER. */
    /* False for nil, true for t and for a number, so that any non-nil
       value that is not a string counts as true, as in Lisp. */
    bool flag;
} portal_option;

/* A rectangle in a frame, in Emacs's frame pixels, as
   `window-inside-pixel-edges' measures them: the origin is the top left of
   the frame's native content area, and y grows downward.  WIDTH and HEIGHT
   are positive, and every value fits in 32 bits.  The platform converts it
   to its own coordinates and scale; on macOS, Emacs's pixels are AppKit
   points, so only the y axis flips.  Screens and the status panel use the
   same type on another plane; see portal_screens. */
typedef struct portal_rect {
    int64_t x, y, width, height;
} portal_rect;

/* A view kind (CONTEXT.md). */
typedef enum portal_kind { PORTAL_TERMINAL } portal_kind;

/* A native view, opaque to the core. */
typedef struct portal_view portal_view;

/* Native views.  The core owns every view from create to destroy, and never
   passes a view to the platform after destroying it: it resolves each Lisp
   target to its view, checks the view's kind, and keeps the bookkeeping that
   every kind shares: its identity, whether it is attached, and where.  Each
   primitive either does all it says or, on failure, changes nothing.  Only
   create and attach fail for reasons of their own; any primitive fails when
   the platform cannot run it at all, such as on the wrong thread.

   Create a view of KIND from OPTIONS, detached, with its page or session
   running.  TARGET, such as "web:3", names it in the records it sends; it is
   never reused.  On failure, the platform has already released anything it
   made.  Destroying VIEW ends its page or session, wherever it is; the core
   destroys each view once, when Lisp closes it. */
bool portal_view_create(portal_kind kind, portal_string target, const portal_option *options,
                        size_t count, portal_view **view, portal_text *error);
bool portal_view_destroy(portal_view *view, portal_text *error);
/* Attach VIEW to the frame whose title is FRAME now, at RECT.  The title is
   temporary and unique (docs/adr/0002), so a platform finds the frame again on
   every call and keeps nothing that could go stale.  VIEW may be detached or
   attached to this or another frame; it moves in one step, keeping its page
   or session.  A failed attach, such as for a frame that is gone, leaves VIEW
   where it was. */
bool portal_view_attach(portal_view *view, portal_string frame, portal_rect rect,
                        portal_text *error);
/* Detach an attached VIEW, keeping its page or session and its last size.
   Where a detached view lives is the platform's business: macOS parks it in
   an offscreen window. */
bool portal_view_detach(portal_view *view, portal_text *error);
/* Describe VIEW as a JSON object of flags, integers, integer arrays and
   strings: only what the platform alone knows, such as a page's title or a
   terminal's grid.  The core adds the view's "id", "kind", "visible" and
   "edges", so the platform never reports those. */
bool portal_view_describe(portal_view *view, portal_text *state, portal_text *error);

/* Terminal views.  The core implements the terminal Lisp functions with
   these primitives, each on one terminal, and keeps Portal's rules: it checks
   a terminal's options before creating it, and a theme's name against
   portal_terminal_list_themes before applying it to any terminal.  A
   terminal's options, passed to portal_view_create, are :directory, the
   working directory, a string; :command, a shell command line to run instead
   of the login shell, a string or false; :argv, a JSON array containing a
   program name or path and literal arguments to run through the user's
   interactive login shell, a string or false, mutually exclusive with
   :command; :theme, a name the platform lists, or false for the default;
   :points, the size of its text, a number, which the platform passes
   through portal_terminal_points, or false for PORTAL_TERMINAL_POINTS;
   :quick, a flag; and :fed, a flag, below. The shell loads startup files
   and resolves the program; no Lisp environment snapshot is passed to the
   platform.

   A fed terminal, one created with :fed, runs no process and has no pty:
   its program runs elsewhere, such as in a Rex server's block, and the
   core is its pty.  What the terminal shows is the output the core feeds
   it with portal_terminal_feed.  What it would write to its program, the
   keys it encodes, its mouse reports, pastes and its own reports, such as
   focus changes, it gives the core with portal_terminal_input.  Its grid
   is the one the core gives it with portal_terminal_hold_grid, the grid
   its output is laid out for, whatever the size of its pane; until the
   core gives one, it fills its pane.  It reports the grid its pane would
   hold, at its text's cell size, with portal_terminal_grid, once it can
   and at each change.  It parses off the module thread, and reports with
   portal_terminal_backlog when the output fed and not yet parsed passes
   PORTAL_TERMINAL_BACKLOG bytes, and again when it is down to a quarter of
   that, so that the core stops feeding it meanwhile: the last report says
   how it is, whatever order the crossings were seen in.  It answers no
   query in its output, as whoever produced that output has answered it: a
   second answer would reach the program as typing.  It takes neither
   :command nor :argv, its :directory is
   optional, and it never exits by itself.  It describes no "title",
   "pwd", "program" or "exited" and reports no change of them: the core
   describes those of the program it is fed from (rex.h).

   A terminal describes itself with "ready", whether its engine can draw and
   take input; "title", which the running program may set, "" until it does;
   "pwd", the working directory the running program last reported from this
   host, "" until it does; "program", the executable of the process group in
   the foreground of its pty, the shell at a prompt and the program while one
   runs, "" until known and once its process has ended; "columns" and "rows",
   its grid, 0 until known; "points", the size of its text, a number that
   may be fractional, 0 until known;
   and "exited", whether its process has ended.
   Nothing announces that a shell started a program, so a platform samples
   "program" at each report and about once a second.  Report each change of
   title, working directory, program or exit with portal_terminal_changed,
   below.  A process
   that exits leaves its view open, showing its last output, until Lisp
   closes it; destroying a view ends its process.  Any other fact a platform
   describes, such as macOS's "layer", the class of the renderer's layer, is
   a diagnostic for tests.

   List the names of the themes the terminal engine offers, in any order:
   *NAMES is an array of *COUNT texts, allocated with malloc like each text,
   and the core frees them all. */
bool portal_terminal_list_themes(portal_text **names, size_t *count, portal_text *error);
/* Apply the theme NAME, which the platform listed, or the default theme for a
   null NAME, to TERMINAL.  The default may follow the system's appearance. */
bool portal_terminal_apply_theme(portal_view *terminal, const portal_string *name,
                                 portal_text *error);
/* Show TERMINAL's text at POINTS, which may be fractional and which the
   core has clamped to PORTAL_TERMINAL_MIN_POINTS to
   PORTAL_TERMINAL_MAX_POINTS, from now on, whatever theme it is given
   later.  Its grid reflows, which it describes as new "columns" and
   "rows". */
bool portal_terminal_set_text_size(portal_view *terminal, double points, portal_text *error);
/* Paste TEXT as the user's paste, bracketed if the running program asked. */
bool portal_terminal_paste_text(portal_view *terminal, portal_string text, portal_text *error);
/* Press and release the Enter key. */
bool portal_terminal_press_enter(portal_view *terminal, portal_text *error);
/* Read all of TERMINAL's text, its scrollback and screen.  macOS reads it by
   selecting everything, and leaves that selection active. */
bool portal_terminal_read_text(portal_view *terminal, portal_text *text, portal_text *error);
/* Give TERMINAL, a fed terminal, LENGTH bytes of its program's output,
   which may be any bytes, after the output fed before them.  It parses them
   off the module thread, in order, without answering any query in them,
   and holds them while it cannot parse yet. */
bool portal_terminal_feed(portal_view *terminal, const char *bytes, size_t length,
                          portal_text *error);
/* From the output fed after this call on, TERMINAL, a fed terminal, has a
   grid of COLUMNS by ROWS cells, whatever the size of its pane; the output
   fed before it is parsed on the grid it had.  The grid is drawn from the
   pane's bottom-left corner at the terminal's text size, never scaled:
   clipped at the top and the right where it is larger than the pane, and
   with the theme's background above it and to its right where it is
   smaller, so a shell's prompt and cursor stay in view.  The platform holds
   the output fed after the call while its terminal takes the grid, for at
   most a quarter of a second. */
bool portal_terminal_hold_grid(portal_view *terminal, uint32_t columns, uint32_t rows,
                               portal_text *error);
/* The size of a terminal's text, in points: the one it starts at without
   :points, and the smallest and largest it is shown at. */
enum {
    /* A fed terminal's output waiting to be parsed, in bytes, at which it
       reports a backlog. */
    PORTAL_TERMINAL_BACKLOG = 1 << 19,
    PORTAL_TERMINAL_POINTS = 14,
    PORTAL_TERMINAL_MIN_POINTS = 6,
    PORTAL_TERMINAL_MAX_POINTS = 72,
};

/* Input, for a view of any kind.  The core decides what each key press in a
   view does (native/Core/input.c): the view's app gets it, one of the view's
   shortcuts runs, or it starts a handoff, in which Emacs reads and runs a
   command (docs/terminal-input-bridge.md).  The platform captures keys,
   moves the keyboard, and keeps the native events: the core sees only
   portal_chord values, never replays them.

   Give VIEW the keyboard, if it is attached; or, if VIEW has the keyboard,
   return it to Emacs.  Either reports what changed with portal_input_focus
   before it returns, so the core knows the result. */
bool portal_view_focus(portal_view *view, portal_text *error);
/* Prepare the responder without activating its window. ACQUIRED is
   false for a background window, even when VIEW is its first responder. */
bool portal_view_focus_local(portal_view *view, bool *acquired, portal_text *error);
bool portal_view_unfocus(portal_view *view, portal_text *error);
/* The key events VIEW holds, from a press the core answered
   PORTAL_KEY_HOLD (below): that press, its trigger, and the events after it.
   With REPLAY, deliver the events after the trigger again, in order, ahead
   of any new ones, as if they had just happened, and stop holding them; VIEW
   keeps its trigger.  Without, discard them all, trigger included.  Holding
   nothing, either does nothing. */
bool portal_view_replay(portal_view *view, bool replay, portal_text *error);
/* Deliver VIEW's trigger to the app, as a real press and release of that
   key where VIEW's keyboard input goes.  The core gives VIEW the keyboard
   first.  Fails if VIEW holds no trigger. */
bool portal_view_literal(portal_view *view, portal_text *error);
/* Copy what is selected in VIEW's app to the system clipboard, as the app's
   own Copy command does; with nothing selected, do nothing.  Paste the
   system clipboard where VIEW's keyboard input goes, as the app's own Paste
   command does: a terminal pastes text, bracketed if its program asked. */
bool portal_view_copy(portal_view *view, portal_text *error);
bool portal_view_paste(portal_view *view, portal_text *error);

/* Message sockets, for the core's Rex connections (native/Core/rex.c).  A
   message socket is a connection to a server on this machine that carries
   text messages both ways: a WebSocket (RFC 6455) over a Unix domain socket,
   which no system WebSocket client dials.  What the messages say is the
   core's business and Lisp's; the platform knows nothing of Rex.

   SOCKET is the core's name for the connection, never 0 and never given to
   another one.  Open starts connecting to the Unix socket at PATH and asking
   it for RESOURCE, such as "/api/control", with the subprotocol PROTOCOL,
   and returns at once: the platform dials, upgrades and reads off the
   module thread, so a server that answers slowly or never holds nothing up.
   Open fails only when it cannot start, as for a PATH too long for a socket
   address.  A BINARY socket carries bytes instead of text: its messages,
   both ways, are WebSocket binary messages, which may hold any bytes, and
   a text message from the server ends it as a broken protocol would.

   Send queues TEXT as one message.  Messages go out in the order they were
   sent, those sent before the connection is up once it is, and none after
   it has ended; sending never waits for the server.

   What arrives stays with the platform until the core reads it.  Read sets
   *MESSAGES to the *COUNT messages that arrived since the last read, oldest
   first, an array allocated with malloc like each text, which the core
   frees; a message is whatever text the server sent, with invalid UTF-8
   replaced, or on a binary socket the bytes it sent, as they are.  Read sets *ENDED to whether the connection has ended, so that
   these messages are its last, and then *REASON to why, for people: the
   server could not be reached, refused the upgrade, closed the connection,
   broke the protocol, or went away; and *CODE to the status of the
   server's close frame, such as 1000, or 0 when the connection ended
   without one, as when it dropped.  A connection ends once, and nothing
   arrives after it; otherwise *REASON stays unset and *CODE 0.

   What arrives on a binary socket and has not been read is bounded: past
   PORTAL_SOCKET_UNREAD bytes, the platform stops reading the socket until
   the core reads, so a core that stops reading holds the server back.

   Wait returns once Read would return a message or the end, or after
   MILLISECONDS, whichever comes first, and sets *READY to which: the one
   primitive that blocks the module thread, for a caller that needs an
   answer before going on.

   Close ends the connection, telling the server if it is up, and forgets
   SOCKET: the platform drops what the core has not read and reports nothing
   more for it.  The core closes every socket it opened, an ended one too.

   When a message or the end is ready to read on a socket that had nothing
   to read, call portal_socket_ready, below, from the platform's event loop
   on the module thread; never from inside one of these operations. */
bool portal_socket_open(uint64_t socket, portal_string path, portal_string resource,
                        portal_string protocol, bool binary, portal_text *error);
bool portal_socket_send(uint64_t socket, portal_string text, portal_text *error);
bool portal_socket_read(uint64_t socket, portal_text **messages, size_t *count, bool *ended,
                        int *code, portal_text *reason, portal_text *error);
enum { PORTAL_SOCKET_UNREAD = 1 << 20 };
bool portal_socket_wait(uint64_t socket, uint64_t milliseconds, bool *ready, portal_text *error);
bool portal_socket_close(uint64_t socket, portal_text *error);

/* Timers, implemented by the platform.  Call portal_timer_fired(TOKEN) once,
   from the platform's event loop on the module thread, no sooner than
   MILLISECONDS from now; never from inside this call.  A timer cannot fail
   and is never cancelled: the core cancels one by ignoring its token when it
   fires.  The core chooses TOKEN, which is never 0 and never reused. */
void portal_timer_start(uint64_t token, uint64_t milliseconds);

/* Calls into the core, implemented by the core for the platform. */

/* Send Emacs the record "TYPE TARGET FIELD...", one line of COUNT + 2 words
   joined by spaces.  Each word is nonempty printable ASCII without spaces,
   and the line, with its newline, is at most PIPE_BUF bytes, so each write
   of it is atomic.  Records reach Emacs in the order they are sent: while
   the pipe is full or disconnected, a record waits with those sent after it
   and none is lost.  Returns false only for a record that will never be sent:
   malformed, too long, with no memory to hold it while it waits, or for a
   TARGET that names no open view, before create returns or once Lisp has
   closed it.  Payloads that may be longer stay with the platform, which
   announces them here. */
bool portal_notify(portal_string type, portal_string target, const portal_string *fields,
                   size_t count);
/* A timer from portal_timer_start has fired. */
void portal_timer_fired(uint64_t token);
/* SOCKET, which had nothing to read, has a message or its end to read.  The
   core tells Emacs with a "rex ID" record, and sends no other for that
   connection until Emacs has received what waits.  The core ignores a
   socket it has closed. */
void portal_socket_ready(uint64_t socket);
/* What TARGET's terminal describes changed: its title, its working
   directory, its program or whether it exited.  The core tells Emacs with a "terminal TARGET" record,
   and sends no other for that view until Emacs has inspected it, so a
   program that retitles itself constantly never floods the pipe.  The core
   ignores a call for a target that names no open terminal. */
void portal_terminal_changed(portal_string target);
/* TARGET, a fed terminal, would write LENGTH BYTES, any bytes, to its
   program: keys it encoded, a mouse report, a paste or a report of its
   own, as one write.  Writes reach the core in the order the terminal made
   them.  The core ignores a call for a target that names no fed terminal. */
void portal_terminal_input(portal_string target, const char *bytes, size_t length);
/* TARGET, a fed terminal, is in a pane that holds a grid of COLUMNS by
   ROWS cells now, each CELL_WIDTH by CELL_HEIGHT pixels of the screen it
   is drawn on, or 0 by 0 when the terminal cannot say: the grid the
   terminal would have if it filled its pane, whatever grid it holds.
   Reported once it is known, and again at each change, a change of cell
   size alone included. */
void portal_terminal_grid(portal_string target, uint32_t columns, uint32_t rows,
                          uint32_t cell_width, uint32_t cell_height);
/* TARGET, a fed terminal, has more output waiting to be parsed than
   PORTAL_TERMINAL_BACKLOG bytes (BACKLOGGED), or no more than a quarter of
   that again.  Reported at each change, the last report saying how it is
   now.  The core ignores a call for a target that names no fed terminal. */
void portal_terminal_backlog(portal_string target, bool backlogged);
/* POINTS, a terminal's text size from Lisp, clamped to
   PORTAL_TERMINAL_MIN_POINTS to PORTAL_TERMINAL_MAX_POINTS: the size a new
   terminal starts at.  Lisp derives sizes from Emacs's fonts, so one out of
   range is shown at the nearest limit, not refused; NaN is the smallest. */
double portal_terminal_points(double points);

/* Modifier keys, as Emacs names them.  Which keys are Meta and Super is the
   platform's business: on macOS, Option and Command. */
typedef enum portal_modifier {
    PORTAL_SHIFT = 1 << 0,
    PORTAL_CONTROL = 1 << 1,
    PORTAL_META = 1 << 2,
    PORTAL_SUPER = 1 << 3,
} portal_modifier;

/* A key press: CHARACTER, the Unicode code point the key types with Shift
   but no other modifier, such as 'b' for Control-B and '!' for Shift-1 on a
   US layout, or 0 for a key that types no single character; and the
   portal_modifier bits held.  The core ignores other bits, case, and Shift
   on a character Shift already made. */
typedef struct portal_chord {
    uint32_t character;
    uint32_t modifiers;
} portal_chord;

/* Whether CHORD is the configured return-to-Emacs key (Super-period by
   default). Check key-downs before holding or offering events, including
   during a handoff. On a match return focus and report portal_input_focus
   even if already unfocused, so the handoff ends without waiting for Lisp
   or the app. Releases and modifier changes never trigger escape. */
bool portal_input_is_escape(portal_chord chord);

/* What the platform does with a key press.  PASS: deliver it as it would
   without Portal.  TAKE: drop it.  HOLD: keep it as the view's trigger, and
   hold every key event after it in the view's window, in order, presses,
   repeats, releases and modifier changes alike, without asking the core,
   until portal_view_replay.  While a view holds a trigger, the key events in
   its window are its own, whichever view has the keyboard: the platform asks
   the core about each press there.

   OFFER: deliver it to the view's app, and hold every key event after it in
   the view's window, as for HOLD, until the app has handled it.  Only a web
   view's app is offered keys, as only its page knows whether it uses one.
   If the app used the press, deliver the held events again, in order, ahead
   of any new ones, as if they had just happened.  If not, call
   portal_input_unused with the press, and do what it answers.  An app that
   never answers, such as a page that stopped responding, used the press. */
typedef enum portal_key {
    PORTAL_KEY_PASS,
    PORTAL_KEY_TAKE,
    PORTAL_KEY_HOLD,
    PORTAL_KEY_OFFER,
} portal_key;

/* CHORD was pressed, or REPEAT-ed, in TARGET's view: the view has the
   keyboard, or holds a trigger in the window where the key was pressed.
   Press and repeat only: a release or a modifier change never needs the
   core.  TIME is when the key was pressed, in milliseconds on a clock that
   never goes back, such as the time since the system started: the event's
   own time, not when the platform got to it.  The core may return the
   keyboard to Emacs before answering TAKE, as for a second Escape typed
   quickly (portal-input-double-escape). */
portal_key portal_input_key(portal_string target, portal_chord chord, bool repeat, uint64_t time);
/* The app of TARGET's view did not use CHORD, a press or REPEAT the core
   answered PORTAL_KEY_OFFER.  The answer is TAKE: drop the press, and
   deliver what was held after it as for a press the app used; or HOLD: the
   press is now the view's trigger, and the events held after it stay held
   as for PORTAL_KEY_HOLD. */
portal_key portal_input_unused(portal_string target, portal_chord chord, bool repeat);

/* TARGET's view gained or lost the keyboard.  Report each change, whatever
   made it; one the platform makes for the core, before that call returns.
   Report the user moving the keyboard too, before anything changes: a click
   that will give the view the keyboard, and the platform's own way back to
   Emacs, the configured escape chord, which returns the keyboard without
   waiting for a handoff, even when the view does not have it.  A report that neither
   Emacs nor the core caused abandons the view's handoff. */
void portal_input_focus(portal_string target, bool focused);


#endif
