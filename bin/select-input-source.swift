// Select input sources the way the Input menu does, by asking the app with
// keyboard focus to switch through its Text Services Manager port, for
// input-method.fnl. Reads one source ID per line on stdin and answers a line
// each: "ok", "refocus" when the app has to be activated again to take the
// source up, or "unknown ID".
//
// TISSelectInputSource from a process without keyboard focus commits the new
// source system-wide first: the menu bar shows it while the focused app keeps
// typing with the old one, or composes Hangul half-way. The TSM request
// avoids that. Technique from macism (github.com/laishulu/macism, MIT).

import Carbon
import Cocoa

private let rtldDefault = UnsafeMutableRawPointer(bitPattern: -2)

private func sym<T>(_ name: String, _: T.Type) -> T? {
    return dlsym(rtldDefault, name).map { unsafeBitCast($0, to: T.self) }
}

private typealias KeyFocusFn = @convention(c) (
    UnsafeMutablePointer<ProcessSerialNumber>,
    UnsafeMutablePointer<DarwinBoolean>
) -> Int32
private typealias PSNToPIDFn = @convention(c) (
    UnsafePointer<ProcessSerialNumber>, UnsafeMutablePointer<pid_t>
) -> OSStatus
private typealias RemotePortFn = @convention(c) (
    CFAllocator?, CFString, pid_t
) -> Unmanaged<CFMessagePort>?
private typealias FlattenFn = @convention(c) (
    TISInputSource, UnsafeMutablePointer<Unmanaged<AnyObject>?>
) -> DarwinBoolean

private let keyFocus = sym("CPSGetKeyFocusProcess", KeyFocusFn.self)
private let psnToPID = sym("GetProcessPID", PSNToPIDFn.self)
private let remotePort = sym("CFMessagePortCreatePerProcessRemote", RemotePortFn.self)
private let flatten = sym("_CreateFlattenedInputSource", FlattenFn.self)

// The process receiving key events, not always the frontmost app.
private func keyFocusPID() -> pid_t? {
    guard let keyFocus = keyFocus, let psnToPID = psnToPID else { return nil }
    var psn = ProcessSerialNumber()
    var ignored: DarwinBoolean = false
    var pid: pid_t = -1
    guard keyFocus(&psn, &ignored) == 0, psnToPID(&psn, &pid) == noErr, pid > 0
    else { return nil }
    return pid
}

private func selectInFocusedApp(_ source: TISInputSource) -> Bool {
    guard let remotePort = remotePort, let flatten = flatten,
          let pid = keyFocusPID()
    else { return false }
    var flatRef: Unmanaged<AnyObject>?
    guard flatten(source, &flatRef).boolValue,
          let flat = flatRef?.takeRetainedValue()
    else { return false }
    let request = ["tsmInputSourceSelectedInpSrcKey": flat] as CFDictionary
    guard let data = CFPropertyListCreateData(nil, request, .xmlFormat_v1_0, 0, nil)?
            .takeRetainedValue(),
          let port = remotePort(nil, "com.apple.tsm.portname" as CFString, pid)?
            .takeRetainedValue()
    else { return false }
    var reply: Unmanaged<CFData>?
    let status = CFMessagePortSendRequest(
        port, 7, data, 0.3, 0.3, CFRunLoopMode.defaultMode.rawValue, &reply)
    guard status == kCFMessagePortSuccess else { return false }
    if let replyData = reply?.takeRetainedValue(),
       let dict = CFPropertyListCreateWithData(nil, replyData, 0, nil, nil)?
            .takeRetainedValue() as? [String: Any],
       let error = dict["tsmInputModeReplyToServerErrorKey"] as? Int, error != 0 {
        return false
    }
    return true
}

private func source(_ id: String) -> TISInputSource? {
    let props = [kTISPropertyInputSourceID as String: id] as CFDictionary
    let list = TISCreateInputSourceList(props, false)?.takeRetainedValue()
    return (list as? [TISInputSource])?.first
}

private func isInputMethod(_ source: TISInputSource) -> Bool {
    guard let ptr = TISGetInputSourceProperty(source, kTISPropertyInputSourceType)
    else { return false }
    let type = Unmanaged<CFString>.fromOpaque(ptr).takeUnretainedValue() as String
    return type == (kTISTypeKeyboardInputMode as String)
        || type == (kTISTypeKeyboardInputMethodWithoutModes as String)
}

// CPSGetKeyFocusProcess needs a connection to the window server.
_ = NSApplication.shared
setvbuf(stdout, nil, _IOLBF, 0)

while let line = readLine() {
    let id = line.trimmingCharacters(in: .whitespaces)
    guard let s = source(id) else {
        print("unknown \(id)")
        continue
    }
    if isInputMethod(s) && selectInFocusedApp(s) {
        print("ok")
    } else {
        TISSelectInputSource(s)
        print(isInputMethod(s) ? "refocus" : "ok")
    }
}
