import SwiftUI
import UIKit

// Where the pairing URL goes in.
struct ConnectView: View {
    @EnvironmentObject var server: ServerStore
    @State private var text = ""
    @State private var invalid = false
    @State private var scanning = false

    var body: some View {
        NavigationStack {
            Form {
                if let problem = server.problem {
                    Section {
                        Label(problem, systemImage: "exclamationmark.triangle")
                            .foregroundStyle(.orange)
                    }
                }
                Section {
                    TextField("https://my-mac.local:4367/?leksah-token=…&leksah-cert=…", text: $text, axis: .vertical)
                        .textInputAutocapitalization(.never)
                        .autocorrectionDisabled()
                        .keyboardType(.URL)
                        .font(.system(.footnote, design: .monospaced))
                    Button {
                        scanning = true
                    } label: {
                        Label("Scan QR Code", systemImage: "qrcode.viewfinder")
                    }
                    Button {
                        if let s = UIPasteboard.general.string { text = s }
                    } label: {
                        Label("Paste", systemImage: "doc.on.clipboard")
                    }
                } header: {
                    Text("Pairing URL")
                } footer: {
                    Text("On the Mac, turn on remote access once (`leksah-cmd remote "
                         + "enable`, then restart leksah). Then choose Workspace ▸ Pair a "
                         + "Phone… in leksah and scan the code it shows. The phone and "
                         + "the Mac must be on the same network.")
                }
                if invalid {
                    Text("That is not a leksah pairing code or URL.")
                        .foregroundStyle(.red)
                }
                if server.redeeming {
                    HStack { ProgressView(); Text("Pairing…") }
                }
                Section {
                    Button("Connect") {
                        invalid = !server.accept(text)
                    }
                    .disabled(text.isEmpty || server.redeeming)
                    if server.pairingURL != nil {
                        Button("Cancel") { server.showingConnect = false }
                    }
                }
            }
            .navigationTitle("Connect to leksah")
            .sheet(isPresented: $scanning) {
                ScanView { code in
                    scanning = false
                    // (A pairing code is not kept in the text field: it is
                    // used up at once.)
                    if server.accept(code) {
                        invalid = false
                    } else {
                        text = code
                        invalid = true
                    }
                }
                .ignoresSafeArea()
            }
        }
        .onAppear {
            if text.isEmpty, let url = server.pairingURL { text = url.absoluteString }
        }
    }
}
