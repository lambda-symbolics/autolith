class Autolith < Formula
  desc "Self-modifying Common Lisp agent"
  homepage "https://github.com/lambda-symbolics/autolith"
  license "ISC"

  depends_on :macos
  depends_on "openssl@4"

  on_macos do
    on_arm do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.75.0/autolith-v0.75.0-arm64-darwin.tar.gz"
      sha256 "faf7791b6e8141d229f8f1ab0c52f9dc768e7ed48322a9114e1957a564398919"
    end

    on_intel do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.75.0/autolith-v0.75.0-x86_64-darwin.tar.gz"
      sha256 "5696ea42dcc2a22db4b02b647aa45d363828461c5adac12b1967aacbe90db676"
    end
  end

  def install
    payload = Pathname(Dir["autolith-*"].first || ".")
    (libexec/"payload").install Dir["#{payload}/*"]
    bin.install_symlink libexec/"payload/bin/autolith"
  end

  def caveats
    <<~EOS
      Autolith keeps conversations, images, and settings in
      ~/.local/share/autolith by default. Use `brew upgrade autolith`
      to update this installation.
    EOS
  end

  test do
    assert_match "version=#{version}\n", shell_output("#{bin}/autolith --autolith-release-probe")
  end
end
