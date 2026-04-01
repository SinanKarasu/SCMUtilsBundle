import Foundation

public enum SCMUtilsBundleSupport {
    public static let bundle: Bundle = .module

    public static let bundleRootURL: URL? = {
        bundle.resourceURL?.resolvingSymlinksInPath()
    }()

    public static let bootstrapURL = resourceURL(
        relativePath: "Bootstrap/scmutils_lispkit_bootstrap.scm"
    )

    public static let lispKitRootURL = resourceURL(
        relativePath: "LispKit/scmutils-20230902",
        isDirectory: true
    )

    public static let upstreamRootURL = resourceURL(
        relativePath: "Upstream/scmutils-20230902",
        isDirectory: true
    )

    public static let installScriptURL = resourceURL(
        relativePath: "Upstream/scmutils-20230902/install.sh"
    )

    public static let sourceLoaderURL = resourceURL(
        relativePath: "Upstream/scmutils-20230902/load.scm"
    )

    public static let sourceLoaderRealURL = resourceURL(
        relativePath: "Upstream/scmutils-20230902/load-real.scm"
    )

    public static let buildScriptURL = resourceURL(
        relativePath: "scripts/build_scmutils_bundle.py"
    )

    public static let probeScriptURL = resourceURL(
        relativePath: "scripts/scmutils_compat_probe.py"
    )

    public static var isAvailable: Bool {
        bootstrapURL != nil
    }

    private static func resourceURL(relativePath: String, isDirectory: Bool = false) -> URL? {
        guard let bundleRootURL else {
            return nil
        }
        let candidate = bundleRootURL.appendingPathComponent(relativePath, isDirectory: isDirectory)
        guard FileManager.default.fileExists(atPath: candidate.path) else {
            return nil
        }
        return candidate.resolvingSymlinksInPath()
    }
}
