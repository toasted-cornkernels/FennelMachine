// Prints the processes recording from an audio input or playing to an output,
// one per line, tab-separated: the pid of the app responsible for the process
// (Safari for its WebKit helpers), the process's own pid, and whether it
// records and whether it plays, as 1 or 0. Needs macOS 14's audio process
// objects.
import CoreAudio
import Foundation

@_silgen_name("responsibility_get_pid_responsible_for_pid")
func responsiblePid(_ pid: pid_t) -> pid_t

func address(_ selector: AudioObjectPropertySelector) -> AudioObjectPropertyAddress {
    AudioObjectPropertyAddress(mSelector: selector,
                               mScope: kAudioObjectPropertyScopeGlobal,
                               mElement: kAudioObjectPropertyElementMain)
}

func scalar<T: FixedWidthInteger>(_ object: AudioObjectID, _ selector: AudioObjectPropertySelector, _ type: T.Type) -> T? {
    var addr = address(selector)
    var value: T = 0
    var size = UInt32(MemoryLayout<T>.size)
    return AudioObjectGetPropertyData(object, &addr, 0, nil, &size, &value) == noErr ? value : nil
}

func processes() -> [AudioObjectID] {
    let system = AudioObjectID(kAudioObjectSystemObject)
    var addr = address(kAudioHardwarePropertyProcessObjectList)
    var size: UInt32 = 0
    guard AudioObjectGetPropertyDataSize(system, &addr, 0, nil, &size) == noErr else { return [] }
    var ids = [AudioObjectID](repeating: 0, count: Int(size) / MemoryLayout<AudioObjectID>.size)
    guard AudioObjectGetPropertyData(system, &addr, 0, nil, &size, &ids) == noErr else { return [] }
    return ids
}

for process in processes() {
    let input = scalar(process, kAudioProcessPropertyIsRunningInput, UInt32.self) ?? 0
    let output = scalar(process, kAudioProcessPropertyIsRunningOutput, UInt32.self) ?? 0
    guard input != 0 || output != 0,
          let pid = scalar(process, kAudioProcessPropertyPID, Int32.self) else { continue }
    let responsible = responsiblePid(pid)
    print("\(responsible > 0 ? responsible : pid)\t\(pid)\t\(input != 0 ? 1 : 0)\t\(output != 0 ? 1 : 0)")
}
