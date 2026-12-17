class Autolith < Formula
  desc "Self-modifying Common Lisp agent"
  homepage "https://github.com/lambda-symbolics/autolith"
  license "ISC"

  depends_on :macos
  depends_on "openssl@4"

  on_macos do
    on_arm do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.77.2/autolith-v0.77.2-arm64-darwin.tar.gz"
      sha256 "5e9f4029442bccfb2f769c5c3a3c3448ae061503a514d37d8020621ee853c1f6"
    end

    on_intel do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.77.2/autolith-v0.77.2-x86_64-darwin.tar.gz"
      sha256 "1079e3d00ed765a2844a5ccacdecc8a3f1b2b2ba00d8d4c46fa554eabfdc809f"
    end
  end

  def install
    payload = Pathname(Dir["autolith-*"].first || ".")
    (libexec/"payload").install Dir["#{payload}/*"]
    bin.install_symlink libexec/"payload/bin/autolith"
    bin.install_symlink libexec/"payload/bin/autolithd"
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
