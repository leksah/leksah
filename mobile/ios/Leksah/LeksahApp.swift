import SwiftUI

// Leksah for iOS: a remote client for the leksah IDE running on your Mac.
//
// leksah's UI is a web page served by leksah itself, so this app is a full
// screen WKWebView pointed at it.  Nothing of the IDE runs on the phone: the
// builds, terminals, language servers and agents all stay on the Mac.
//
// Pairing: on the Mac, `leksah-cmd remote enable` makes a token and prints a
// URL such as http://my-mac.local:3367/?leksah-token=….  Paste it into the
// connect screen (Universal Clipboard carries a copy on the Mac to the phone).
// The app keeps it in the Keychain and opens it on every launch; leksah
// exchanges the token for a cookie and redirects to the IDE.
@main
struct LeksahApp: App {
    @StateObject private var server = ServerStore()

    var body: some Scene {
        WindowGroup {
            RootView()
                .environmentObject(server)
                .preferredColorScheme(.dark)
        }
    }
}

struct RootView: View {
    @EnvironmentObject var server: ServerStore

    var body: some View {
        if let url = server.pairingURL, !server.showingConnect {
            RemoteView(url: url)
                .ignoresSafeArea(.container, edges: .bottom)
                .background(Color(red: 0.12, green: 0.12, blue: 0.13))
        } else {
            ConnectView()
        }
    }
}
