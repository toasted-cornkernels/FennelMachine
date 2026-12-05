// pin-window WINDOW-ID: keep a window on top of all others.
//
// macOS only lets an app raise its own windows above everyone else's, so
// this floats a live copy of the window (ScreenCaptureKit) over every other
// window whenever something covers the real one, and hides the copy when
// nothing does. Clicking the copy prints "click" so Hammerspoon can bring
// the real window forward. Exits when the window closes, when stdin closes
// or when Hammerspoon goes away.
//
// Prints one event per line: "ready", "click", "gone", "error MESSAGE".

import AppKit
import ScreenCaptureKit

func say(_ line: String) {
    print(line)
    fflush(stdout)
}

func die(_ message: String) -> Never {
    say("error " + message.replacingOccurrences(of: "\n", with: " "))
    exit(1)
}

let windowID: CGWindowID = {
    guard CommandLine.arguments.count == 2, let id = CGWindowID(CommandLine.arguments[1])
    else { die("usage: pin-window WINDOW-ID") }
    return id
}()

let parent = getppid()

func bounds(_ info: [String: Any]) -> CGRect? {
    guard let dict = info[kCGWindowBounds as String] as! CFDictionary? else { return nil }
    return CGRect(dictionaryRepresentation: dict)
}

/// The window's frame in Cocoa coordinates, or nil once it has closed.
func pinnedFrame() -> NSRect? {
    guard let list = CGWindowListCopyWindowInfo([.optionIncludingWindow], windowID)
            as? [[String: Any]],
          let info = list.first, let r = bounds(info)
    else { return nil }
    let top = NSScreen.screens.first?.frame.maxY ?? 0
    return NSRect(x: r.minX, y: top - r.maxY, width: r.width, height: r.height)
}

/// Whether an ordinary window overlaps the pinned window from in front. The
/// app's own windows inside it (Safari's status bar, popovers) belong to it.
/// Nil when the window isn't on screen (minimized, hidden, on another Space).
func covered() -> Bool? {
    guard let list = CGWindowListCopyWindowInfo([.optionOnScreenOnly, .excludeDesktopElements],
                                                kCGNullWindowID) as? [[String: Any]]
    else { return nil }
    var above: [(rect: CGRect, pid: pid_t)] = []
    for info in list {
        let id = info[kCGWindowNumber as String] as? CGWindowID
        let pid = info[kCGWindowOwnerPID as String] as? pid_t ?? 0
        guard let r = bounds(info) else { continue }
        if id == windowID {
            return above.contains { w in
                let overlap = w.rect.intersection(r)
                return overlap.width > 1 && overlap.height > 1
                    && !(w.pid == pid && r.insetBy(dx: -1, dy: -1).contains(w.rect))
            }
        }
        let layer = info[kCGWindowLayer as String] as? Int ?? 0
        let alpha = info[kCGWindowAlpha as String] as? Double ?? 1
        if layer == 0 && alpha > 0 && pid != getpid() { above.append((r, pid)) }
    }
    return nil
}

final class CopyView: NSView {
    override var isFlipped: Bool { true }
    override func acceptsFirstMouse(for event: NSEvent?) -> Bool { true }
    override func mouseDown(with event: NSEvent) { Pin.shared.clicked() }
    override func rightMouseDown(with event: NSEvent) { Pin.shared.clicked() }
}

final class Pin: NSObject, SCStreamOutput, SCStreamDelegate {
    static let shared = Pin()

    let panel = NSPanel(contentRect: .zero,
                        styleMask: [.borderless, .nonactivatingPanel],
                        backing: .buffered, defer: false)
    let view = CopyView()
    var stream: SCStream?
    var scale: CGFloat = 2
    var captured = CGSize.zero
    var quietUntil = Date.distantPast
    let frames = DispatchQueue(label: "pin-window.frames")

    func setUp() {
        panel.level = .floating
        panel.isOpaque = false
        panel.backgroundColor = .clear
        panel.hasShadow = true
        panel.hidesOnDeactivate = false
        panel.isReleasedWhenClosed = false
        panel.collectionBehavior = [.ignoresCycle, .fullScreenAuxiliary]
        view.wantsLayer = true
        view.layer?.contentsGravity = .resize
        panel.contentView = view
    }

    func start() {
        SCShareableContent.getExcludingDesktopWindows(false, onScreenWindowsOnly: false) {
            content, error in
            if let error { die("can't see windows (Screen Recording permission?): \(error.localizedDescription)") }
            guard let window = content?.windows.first(where: { $0.windowID == windowID })
            else { die("no window \(windowID)") }
            DispatchQueue.main.async { self.capture(window) }
        }
    }

    func capture(_ window: SCWindow) {
        let filter = SCContentFilter(desktopIndependentWindow: window)
        scale = CGFloat(filter.pointPixelScale)
        let stream = SCStream(filter: filter, configuration: configuration(window.frame.size),
                              delegate: self)
        do {
            try stream.addStreamOutput(self, type: .screen, sampleHandlerQueue: frames)
        } catch { die("can't capture: \(error.localizedDescription)") }
        self.stream = stream
        stream.startCapture { error in
            if let error { die("can't capture: \(error.localizedDescription)") }
            DispatchQueue.main.async {
                say("ready")
                self.update()
            }
        }
    }

    func configuration(_ size: CGSize) -> SCStreamConfiguration {
        let c = SCStreamConfiguration()
        captured = size
        c.width = max(1, Int(size.width * scale))
        c.height = max(1, Int(size.height * scale))
        c.showsCursor = false
        c.pixelFormat = kCVPixelFormatType_32BGRA
        c.minimumFrameInterval = CMTime(value: 1, timescale: 60)
        c.queueDepth = 4
        return c
    }

    func stream(_ stream: SCStream, didOutputSampleBuffer sample: CMSampleBuffer,
                of type: SCStreamOutputType) {
        guard type == .screen, sample.isValid,
              let attachments = CMSampleBufferGetSampleAttachmentsArray(sample, createIfNecessary: false)
                as? [[SCStreamFrameInfo: Any]],
              let raw = attachments.first?[.status] as? Int,
              SCFrameStatus(rawValue: raw) == .complete,
              let pixels = CMSampleBufferGetImageBuffer(sample),
              let surface = CVPixelBufferGetIOSurface(pixels)?.takeUnretainedValue()
        else { return }
        DispatchQueue.main.async {
            CATransaction.begin()
            CATransaction.setDisableActions(true)
            self.view.layer?.contents = surface
            CATransaction.commit()
        }
    }

    func stream(_ stream: SCStream, didStopWithError error: Error) {
        die("capture stopped: \(error.localizedDescription)")
    }

    func clicked() {
        panel.orderOut(nil)
        quietUntil = Date().addingTimeInterval(0.6)
        say("click")
    }

    func update() {
        if getppid() != parent { exit(0) }
        guard let frame = pinnedFrame() else {
            say("gone")
            exit(0)
        }
        if panel.frame != frame { panel.setFrame(frame, display: false) }
        if frame.size != captured, let stream {
            stream.updateConfiguration(configuration(frame.size)) { _ in }
        }
        let show = covered() == true && Date() >= quietUntil
        if show && !panel.isVisible {
            panel.orderFrontRegardless()
        } else if !show && panel.isVisible {
            panel.orderOut(nil)
        }
    }

    func soon() {
        for delay in [0.05, 0.2] {
            DispatchQueue.main.asyncAfter(deadline: .now() + delay) { self.update() }
        }
    }
}

let app = NSApplication.shared
app.setActivationPolicy(.accessory)
let pin = Pin.shared
pin.setUp()

Timer.scheduledTimer(withTimeInterval: 0.25, repeats: true) { _ in pin.update() }
let workspace = NSWorkspace.shared.notificationCenter
for name in [NSWorkspace.didActivateApplicationNotification,
             NSWorkspace.activeSpaceDidChangeNotification,
             NSWorkspace.didHideApplicationNotification,
             NSWorkspace.didUnhideApplicationNotification] {
    workspace.addObserver(forName: name, object: nil, queue: .main) { _ in pin.soon() }
}

Thread.detachNewThread {
    while let line = readLine() {
        if line == "quit" { break }
    }
    exit(0)
}

pin.start()
app.run()
