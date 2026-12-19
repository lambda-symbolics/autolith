class Autolith < Formula
  desc "Self-modifying Common Lisp agent"
  homepage "https://github.com/lambda-symbolics/autolith"
  license "ISC"

  depends_on :macos
  depends_on "openssl@4"

  on_macos do
    on_arm do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.77.5/autolith-v0.77.5-arm64-darwin.tar.gz"
      sha256 "dcef49d2b2d17cffe5950343db43e5dd71260c98dffa3a096d895495e8c186a2"
    end

    on_intel do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.77.5/autolith-v0.77.5-x86_64-darwin.tar.gz"
      sha256 "cd8e17174aeb433b0a0ca394f3bf4cabcd28019894ba2d9057a1c3bcb1eedaa8"
    end
  end

  def install
    payload = Pathname(Dir["autolith-*"].first || ".")
    (libexec/"payload").install Dir["#{payload}/*"]
    bin.install_symlink libexec/"payload/bin/autolith"
    bin.install_symlink libexec/"payload/bin/autolithd"
    aui = libexec/"payload/bin/aui"
    bin.install_symlink aui if aui.executable?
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
    if (bin/"aui").executable?
      with_env("DISPLAY" => nil, "WAYLAND_DISPLAY" => nil) do
        assert_match "USAGE:", shell_output("#{bin}/aui --help")
        assert_match "aui version #{version}", shell_output("#{bin}/aui --version")
      end
    end
  end
end
