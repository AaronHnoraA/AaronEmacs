// SPDX-License-Identifier: GPL-3.0-or-later
import Foundation
import PortalCore

// The macOS backend of the operations in native/Core/include/portal.h, whose
// comments define ownership. The core calls each one synchronously; it
// copies its arguments, runs on the main actor, and returns memory the core
// frees. A `portal_view` is a retained `NativeView`, which the core owns from
// create to destroy. Nothing here sees an Emacs value or environment. The
// timer primitive is in CoreCalls.swift, which the standalone checks share.

/// Uninitialized memory for COUNT values, allocated for the bindings to free.
private func allocate<T>(_ type: T.Type, _ count: Int) -> UnsafeMutablePointer<T> {
    malloc(max(count, 1) * MemoryLayout<T>.stride)!.bindMemory(to: type, capacity: max(count, 1))
}

/// VALUE's UTF-8, allocated for the bindings to free.
private func owned(_ value: String) -> portal_text {
    var value = value
    return value.withUTF8 { bytes in
        let data = allocate(CChar.self, bytes.count)
        if let base = bytes.baseAddress { memcpy(data, base, bytes.count) }
        return portal_text(data: data, length: bytes.count)
    }
}

/// BYTES, which may be anything, allocated for the core to free.
private func owned(bytes: Data) -> portal_text {
    let data = allocate(CChar.self, bytes.count + 1)
    bytes.withUnsafeBytes { if let base = $0.baseAddress { memcpy(data, base, bytes.count) } }
    data[bytes.count] = 0
    return portal_text(data: data, length: bytes.count)
}

/// Run BODY on the main actor, Emacs's thread, or describe its failure in FAILURE.
private func perform<T: Sendable>(_ failure: UnsafeMutablePointer<portal_text>,
                                  _ body: @MainActor () throws -> T) -> T? {
    do {
        guard Thread.isMainThread else { throw NativeError.message("Native calls require Emacs's main thread") }
        return try MainActor.assumeIsolated(body)
    } catch {
        let message = if case NativeError.message(let text) = error { text } else { error.localizedDescription }
        failure.pointee = owned(message)
        return nil
    }
}

/// Run BODY as above, then store the text it returns in OUTPUT.
private func perform(_ failure: UnsafeMutablePointer<portal_text>, into output: UnsafeMutablePointer<portal_text>,
                     _ body: @MainActor () throws -> String) -> Bool {
    guard let text = perform(failure, body) else { return false }
    output.pointee = owned(text)
    return true
}

/// VALUE as JSON text.
private func json(_ value: Any) throws -> String {
    String(decoding: try JSONSerialization.data(withJSONObject: value, options: [.sortedKeys, .fragmentsAllowed]),
           as: UTF8.self)
}

@_cdecl("portal_socket_open")
public func portalSocketOpen(_ socket: UInt64, _ path: portal_string, _ resource: portal_string,
                             _ subprotocol: portal_string, _ binary: Bool,
                             _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let path = String(copying: path), resource = String(copying: resource)
    let subprotocol = String(copying: subprotocol)
    return perform(error) {
        try MessageSockets.open(socket, path: path, resource: resource, subprotocol: subprotocol,
                                binary: binary)
    } != nil
}

@_cdecl("portal_socket_send")
public func portalSocketSend(_ socket: UInt64, _ text: portal_string,
                             _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let bytes = Data(bytes: text.data, count: text.length)
    return perform(error) { try MessageSockets.socket(socket).send(bytes) } != nil
}

@_cdecl("portal_socket_read")
public func portalSocketRead(_ socket: UInt64,
                             _ messages: UnsafeMutablePointer<UnsafeMutablePointer<portal_text>?>,
                             _ count: UnsafeMutablePointer<Int>, _ ended: UnsafeMutablePointer<Bool>,
                             _ code: UnsafeMutablePointer<Int32>,
                             _ reason: UnsafeMutablePointer<portal_text>,
                             _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    guard let read = perform(error, { try MessageSockets.socket(socket).read() }) else { return false }
    let array = allocate(portal_text.self, read.messages.count)
    for (index, message) in read.messages.enumerated() { (array + index).initialize(to: owned(bytes: message)) }
    messages.pointee = array
    count.pointee = read.messages.count
    ended.pointee = read.reason != nil
    code.pointee = Int32(read.code)
    if let why = read.reason { reason.pointee = owned(why) }
    return true
}

/// The one primitive that blocks Emacs's thread, for as long as the core asks.
@_cdecl("portal_socket_wait")
public func portalSocketWait(_ socket: UInt64, _ milliseconds: UInt64, _ ready: UnsafeMutablePointer<Bool>,
                             _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    guard let found = perform(error, { try MessageSockets.socket(socket) }) else { return false }
    ready.pointee = found.wait(milliseconds: milliseconds)
    return true
}

@_cdecl("portal_socket_close")
public func portalSocketClose(_ socket: UInt64, _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    perform(error) { try MessageSockets.close(socket) } != nil
}

/// The `NativeView` the core holds as VIEW.
private func native(_ view: OpaquePointer) -> NativeView {
    Unmanaged<NativeView>.fromOpaque(UnsafeRawPointer(view)).takeUnretainedValue()
}

/// VIEW's session, which the core has checked is of KIND.
@MainActor
private func session<Kind: PortalView>(_ view: NativeView, as kind: Kind.Type) throws -> Kind {
    guard let session = view.kind as? Kind else {
        throw NativeError.message("The core passed a view of another kind")
    }
    return session
}

@_cdecl("portal_view_create")
public func portalViewCreate(_ kind: portal_kind, _ target: portal_string,
                             _ options: UnsafePointer<portal_option>?, _ count: Int,
                             _ view: UnsafeMutablePointer<OpaquePointer?>,
                             _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let target = String(copying: target)
    var values: [String: ViewOption] = [:]
    for option in UnsafeBufferPointer(start: options, count: count) {
        values[String(copying: option.name)] = option.is_string ? .string(String(copying: option.string))
            : option.is_number ? .number(option.number) : .flag(option.flag)
    }
    let options = ViewOptions(values: values)
    precondition(kind == PORTAL_TERMINAL)
    guard let created = perform(error, { try NativeView(TerminalSession.self, target: target, options: options) }) else {
        return false
    }
    view.pointee = OpaquePointer(Unmanaged.passRetained(created).toOpaque())
    return true
}

@_cdecl("portal_view_destroy")
public func portalViewDestroy(_ view: OpaquePointer, _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let native = native(view)
    guard perform(error, { native.close() }) != nil else { return false }
    Unmanaged<NativeView>.fromOpaque(UnsafeRawPointer(view)).release()
    return true
}

/// Find the frame by its temporary title on every call; nothing is cached.
@_cdecl("portal_view_attach")
public func portalViewAttach(_ view: OpaquePointer, _ frame: portal_string, _ rect: portal_rect,
                             _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let view = native(view), title = String(copying: frame)
    let content = CGRect(x: Int(rect.x), y: Int(rect.y), width: Int(rect.width), height: Int(rect.height))
    return perform(error) {
        guard let host = NativeHost.bind(title: title) else {
            throw NativeError.message("Cannot find the requested native Emacs frame")
        }
        try view.attach(to: host, rectangle: content)
    } != nil
}

@_cdecl("portal_view_detach")
public func portalViewDetach(_ view: OpaquePointer, _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let view = native(view)
    return perform(error) { view.detach() } != nil
}

@_cdecl("portal_view_describe")
public func portalViewDescribe(_ view: OpaquePointer, _ state: UnsafeMutablePointer<portal_text>,
                               _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let view = native(view)
    return perform(error, into: state) {
        var object: [String: Any] = [:]
        for (name, value) in view.describe() {
            switch value {
            case .flag(let flag): object[name] = flag
            case .integer(let integer): object[name] = integer
            case .integers(let integers): object[name] = integers
            case .number(let number): object[name] = number
            case .string(let text): object[name] = text
            }
        }
        return try json(object)
    }
}

@_cdecl("portal_terminal_list_themes")
public func portalTerminalListThemes(_ names: UnsafeMutablePointer<UnsafeMutablePointer<portal_text>?>,
                                     _ count: UnsafeMutablePointer<Int>,
                                     _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    guard let themes = perform(error, { Terminals.themeNames() }) else { return false }
    let array = allocate(portal_text.self, themes.count)
    for (index, name) in themes.enumerated() { (array + index).initialize(to: owned(name)) }
    names.pointee = array
    count.pointee = themes.count
    return true
}

@_cdecl("portal_terminal_apply_theme")
public func portalTerminalApplyTheme(_ terminal: OpaquePointer, _ name: UnsafePointer<portal_string>?,
                                     _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let terminal = native(terminal), name = name.map { String(copying: $0.pointee) }
    return perform(error) { try session(terminal, as: TerminalSession.self).applyTheme(name) } != nil
}

@_cdecl("portal_terminal_set_text_size")
public func portalTerminalSetTextSize(_ terminal: OpaquePointer, _ points: Double,
                                      _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let terminal = native(terminal)
    return perform(error) { try session(terminal, as: TerminalSession.self).setTextSize(points) } != nil
}

@_cdecl("portal_terminal_paste_text")
public func portalTerminalPasteText(_ terminal: OpaquePointer, _ text: portal_string,
                                    _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let terminal = native(terminal), text = String(copying: text)
    return perform(error) { try session(terminal, as: TerminalSession.self).paste(text) } != nil
}

@_cdecl("portal_terminal_press_enter")
public func portalTerminalPressEnter(_ terminal: OpaquePointer, _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let terminal = native(terminal)
    return perform(error) { try session(terminal, as: TerminalSession.self).pressEnter() } != nil
}

@_cdecl("portal_terminal_read_text")
public func portalTerminalReadText(_ terminal: OpaquePointer, _ text: UnsafeMutablePointer<portal_text>,
                                   _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let terminal = native(terminal)
    return perform(error, into: text) { try session(terminal, as: TerminalSession.self).text() }
}

@_cdecl("portal_terminal_feed")
public func portalTerminalFeed(_ terminal: OpaquePointer, _ bytes: UnsafePointer<CChar>?, _ length: Int,
                               _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let terminal = native(terminal)
    let output = bytes.map { Data(bytes: $0, count: length) } ?? Data()
    return perform(error) { try session(terminal, as: TerminalSession.self).feed(output) } != nil
}

@_cdecl("portal_terminal_hold_grid")
public func portalTerminalHoldGrid(_ terminal: OpaquePointer, _ columns: UInt32, _ rows: UInt32,
                                   _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let terminal = native(terminal)
    return perform(error) {
        try session(terminal, as: TerminalSession.self).holdGrid(columns: columns, rows: rows)
    } != nil
}

@_cdecl("portal_view_focus")
public func portalViewFocus(_ view: OpaquePointer, _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let view = native(view)
    return perform(error) { view.kind.input.focus() } != nil
}

@_cdecl("portal_view_focus_local")
public func portalViewFocusLocal(_ view: OpaquePointer, _ acquired: UnsafeMutablePointer<Bool>,
                                 _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let view = native(view)
    guard let focused = perform(error, { view.kind.input.focus(activateWindow: false) }) else { return false }
    acquired.pointee = focused
    return true
}

@_cdecl("portal_view_unfocus")
public func portalViewUnfocus(_ view: OpaquePointer, _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let view = native(view)
    return perform(error) { view.kind.input.unfocus() } != nil
}

@_cdecl("portal_view_replay")
public func portalViewReplay(_ view: OpaquePointer, _ replay: Bool,
                             _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let view = native(view)
    return perform(error) { replay ? view.kind.input.replay() : view.kind.input.discard() } != nil
}

@_cdecl("portal_view_copy")
public func portalViewCopy(_ view: OpaquePointer, _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let view = native(view)
    return perform(error) { try view.kind.copy() } != nil
}

@_cdecl("portal_view_paste")
public func portalViewPaste(_ view: OpaquePointer, _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let view = native(view)
    return perform(error) { try view.kind.paste() } != nil
}

@_cdecl("portal_view_literal")
public func portalViewLiteral(_ view: OpaquePointer, _ error: UnsafeMutablePointer<portal_text>) -> Bool {
    let view = native(view)
    return perform(error) { try view.kind.input.literal() } != nil
}
