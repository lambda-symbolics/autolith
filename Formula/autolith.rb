class Autolith < Formula
  desc "Self-modifying Common Lisp agent"
  homepage "https://github.com/lambda-symbolics/autolith"
  license "ISC"

  depends_on :macos
  depends_on "openssl@4"

  on_macos do
    on_arm do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.73.1/autolith-v0.73.1-arm64-darwin.tar.gz"
      sha256 "e00871c483b7deb8099e10a26480b33e071277be6cc23a3d7679cf8093dcb613"
    end

    on_intel do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.73.1/autolith-v0.73.1-x86_64-darwin.tar.gz"
      sha256 "24c9121317d1ce22ce2d486bb137bb61e3d6af04148d5d2c22463b046ddf36ef"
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
