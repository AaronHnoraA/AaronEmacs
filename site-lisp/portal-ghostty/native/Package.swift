// swift-tools-version: 6.0
// SPDX-License-Identifier: GPL-3.0-or-later
import Foundation
import PackageDescription

// CMake writes the discovered header path for both builds and SourceKit-LSP.
let native = URL(fileURLWithPath: #filePath).deletingLastPathComponent()
let configuration = native.appendingPathComponent("../../../var/portal-ghostty/emacs-include.txt")
guard let emacsInclude = ProcessInfo.processInfo.environment["EMACS_INCLUDE"]
    ?? (try? String(contentsOf: configuration, encoding: .utf8).trimmingCharacters(in: .whitespacesAndNewlines)) else {
    fatalError("Run build.sh to locate emacs-module.h")
}
// libghostty-spm at the release libghostty-spm.json pins, with patches/libghostty-spm
// applied: CMake's configure step makes this copy in its build directory and names
// it here; SourceKit-LSP uses the same build directory.
let libghosttySPM = ProcessInfo.processInfo.environment["PORTAL_LIBGHOSTTY_SPM"]
    ?? "../../../var/portal-ghostty/libghostty-spm"
guard FileManager.default.fileExists(atPath: URL(fileURLWithPath: libghosttySPM, relativeTo: native)
    .appendingPathComponent("Package.swift").path) else {
    fatalError("Run build.sh to prepare libghostty-spm")
}

let package = Package(
    name: "Portal",
    platforms: [.macOS(.v13)],
    products: [.library(name: "portal", type: .dynamic, targets: ["Portal"])],
    dependencies: [
        .package(path: libghosttySPM)
    ],
    targets: [
        .target(name: "PortalCore", path: "Core",
                cSettings: [.unsafeFlags(["-I", emacsInclude, "-Wall", "-Wextra", "-Werror"])]),
        // The macOS backend; all Swift features share one target.
        .target(name: "Portal", dependencies: [
            "PortalCore", .product(name: "GhosttyTerminal", package: "libghostty-spm"),
            .product(name: "GhosttyTheme", package: "libghostty-spm")
        ], path: ".", exclude: ["Core", "Info.plist", "libghostty-spm.json", "patches"],
           sources: ["Backend.swift", "CoreCalls.swift", "NativeHost.swift", "NativeInput.swift",
                     "Views.swift", "Terminal.swift", "MessageSocket.swift"],
           swiftSettings: [.unsafeFlags(["-warnings-as-errors"])])
    ]
)
