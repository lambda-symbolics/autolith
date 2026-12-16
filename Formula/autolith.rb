class Autolith < Formula
  desc "Self-modifying Common Lisp agent"
  homepage "https://github.com/lambda-symbolics/autolith"
  license "ISC"

  depends_on :macos
  depends_on "openssl@4"

  on_macos do
    on_arm do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.77.1/autolith-v0.77.1-arm64-darwin.tar.gz"
      sha256 "0f3b115edb77307617ea71f8a1e34fe4cead49a2095f558d64339754235d4d0e"
    end

    on_intel do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.77.1/autolith-v0.77.1-x86_64-darwin.tar.gz"
      sha256 "e2a1b3d38cdee2773c510bd060fe50a26070a807224bc0b8bcb25d493f57df67"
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
