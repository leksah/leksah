import Foundation
import Security

// The pairing URL (it carries the token, so it lives in the Keychain), and
// whether the connect screen is up.
final class ServerStore: ObservableObject {
    @Published private(set) var pairingURL: URL?
    @Published var showingConnect = false
    // Why the connect screen came back, if it was not the user's choice.
    @Published var problem: String?

    private static let account = "pairing-url"
    private static let service = Bundle.main.bundleIdentifier ?? "org.leksah.remote"

    init() {
        if let s = Self.readKeychain(), let url = URL(string: s) {
            pairingURL = url
        }
        // A pairing URL baked in by `LEKSAH_PAIRING_URL=… ./build.sh` (see
        // README.md): taken the first time a build carrying it runs, so a
        // reinstall with a new URL replaces the old one, but a server the user
        // picked since is kept.
        let defaults = UserDefaults.standard
        if let baked = Bundle.main.object(forInfoDictionaryKey: "LeksahPairingURL") as? String,
           let url = Self.parse(baked),
           defaults.string(forKey: "bakedPairingURL") != baked {
            defaults.set(baked, forKey: "bakedPairingURL")
            Self.writeKeychain(url.absoluteString)
            pairingURL = url
        }
    }

    // A URL leksah-cmd printed: http(s), a host, and the token.
    static func parse(_ text: String) -> URL? {
        let trimmed = text.trimmingCharacters(in: .whitespacesAndNewlines)
        guard let comps = URLComponents(string: trimmed),
              let scheme = comps.scheme?.lowercased(), scheme == "http" || scheme == "https",
              let host = comps.host, !host.isEmpty,
              let token = comps.queryItems?.first(where: { $0.name == "leksah-token" })?.value,
              token.count >= 32
        else { return nil }
        return comps.url
    }

    func save(_ url: URL) {
        Self.writeKeychain(url.absoluteString)
        pairingURL = url
        problem = nil
        showingConnect = false
    }

    func askAgain(because why: String?) {
        problem = why
        showingConnect = true
    }

    // MARK: Keychain

    private static func query() -> [String: Any] {
        [kSecClass as String: kSecClassGenericPassword,
         kSecAttrService as String: service,
         kSecAttrAccount as String: account]
    }

    private static func readKeychain() -> String? {
        var q = query()
        q[kSecReturnData as String] = true
        q[kSecMatchLimit as String] = kSecMatchLimitOne
        var item: CFTypeRef?
        guard SecItemCopyMatching(q as CFDictionary, &item) == errSecSuccess,
              let data = item as? Data else { return nil }
        return String(data: data, encoding: .utf8)
    }

    private static func writeKeychain(_ value: String) {
        let data = Data(value.utf8)
        SecItemDelete(query() as CFDictionary)
        var q = query()
        q[kSecValueData as String] = data
        q[kSecAttrAccessible as String] = kSecAttrAccessibleAfterFirstUnlockThisDeviceOnly
        SecItemAdd(q as CFDictionary, nil)
    }
}
