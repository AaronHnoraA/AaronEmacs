// SPDX-License-Identifier: GPL-3.0-or-later
import AppKit
import PortalCore

// Calls between Swift and the C core outside the Lisp operations: the core's
// notification pipe, input, terminal changes, and the timer primitive.

extension String {
    /// A copy of borrowed UTF-8 from the core.
    init(copying string: portal_string) {
        self.init(decoding: UnsafeRawBufferPointer(start: string.data, count: string.length), as: UTF8.self)
    }
}

/// Call BODY with each of STRINGS borrowed as a `portal_string`.
private func borrowing<T>(_ strings: [String], _ body: ([portal_string]) -> T) -> T {
    var bytes: [CChar] = []
    var spans: [(start: Int, length: Int)] = []
    for string in strings {
        spans.append((bytes.count, string.utf8.count))
        bytes += string.utf8CString
    }
    return bytes.withUnsafeBufferPointer { bytes in
        body(spans.map { portal_string(data: bytes.baseAddress! + $0.start, length: $0.length) })
    }
}

/// The C core, as Swift features call it.
@MainActor
enum Core {
    /// Send Emacs the record `TYPE TARGET FIELD...` through the core's pipe,
    /// which delivers records in order and waits while the pipe is full or
    /// disconnected. Returns false only for a record that can never be sent.
    @discardableResult
    static func notify(_ type: String, target: String, fields: [String] = []) -> Bool {
        borrowing([type, target] + fields) { words in
            words.withUnsafeBufferPointer { portal_notify($0[0], $0[1], $0.baseAddress! + 2, fields.count) }
        }
    }

    /// What to do with EVENT, a key press in TARGET's view or its window, at
    /// the time it was pressed: a replayed event keeps its own.
    static func key(_ target: String, _ event: NSEvent) -> portal_key {
        let chord = portal_chord(event)
        let time = UInt64(max(event.timestamp, 0) * 1000)
        return borrow(target) { portal_input_key($0, chord, event.isARepeat, time) }
    }

    /// The app of TARGET's view did not use EVENT, a press the core offered it.
    static func unused(_ target: String, _ event: NSEvent) -> portal_key {
        let chord = portal_chord(event)
        return borrow(target) { portal_input_unused($0, chord, event.isARepeat) }
    }

    /// TARGET's view gained or lost the keyboard.
    static func focus(_ target: String, _ focused: Bool) {
        borrow(target) { portal_input_focus($0, focused) }
    }

    private static func borrow<T>(_ text: String, _ body: (portal_string) -> T) -> T {
        text.withCString { body(portal_string(data: $0, length: text.utf8.count)) }
    }

    /// What TARGET's terminal describes changed.
    static func terminalChanged(_ target: String) {
        borrow(target) { portal_terminal_changed($0) }
    }

    /// TARGET, a fed terminal, would write BYTES to its program.
    static func terminalInput(_ target: String, _ bytes: Data) {
        borrow(target) { target in
            bytes.withUnsafeBytes { portal_terminal_input(target, $0.bindMemory(to: CChar.self).baseAddress, $0.count) }
        }
    }

    /// TARGET, a fed terminal, has a grid of COLUMNS by ROWS cells, each
    /// CELL pixels wide and high, or zero when unknown.
    static func terminalGrid(_ target: String, columns: UInt32, rows: UInt32,
                             cellWidth: UInt32, cellHeight: UInt32) {
        borrow(target) { portal_terminal_grid($0, columns, rows, cellWidth, cellHeight) }
    }

    /// TARGET, a fed terminal, has more output waiting to be parsed than it
    /// should take on, or has worked it down.
    static func terminalBacklog(_ target: String, _ backlogged: Bool) {
        borrow(target) { portal_terminal_backlog($0, backlogged) }
    }

}

/// Call the core back from the main run loop, Emacs's thread.
@_cdecl("portal_timer_start")
public func portalTimerStart(_ token: UInt64, _ milliseconds: UInt64) {
    DispatchQueue.main.asyncAfter(deadline: .now() + .milliseconds(Int(milliseconds))) {
        portal_timer_fired(token)
    }
}
