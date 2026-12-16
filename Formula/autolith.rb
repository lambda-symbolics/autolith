class Autolith < Formula
  desc "Self-modifying Common Lisp agent"
  homepage "https://github.com/lambda-symbolics/autolith"
  license "ISC"

  depends_on :macos
  depends_on "openssl@4"

  on_macos do
    on_arm do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.76.0/autolith-v0.76.0-arm64-darwin.tar.gz"
      sha256 "4e8ee735bfb1e5aa32147851cacd4c2ad4aafa0b1aed2244f69c43a30256cae3"
    end

    on_intel do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.76.0/autolith-v0.76.0-x86_64-darwin.tar.gz"
      sha256 "7c47ffd30b2f404de04960e1416cef60f138194a65f8dcc69c72217abf526402"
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
