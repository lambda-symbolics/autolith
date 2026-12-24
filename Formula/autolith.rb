class Autolith < Formula
  desc "Self-modifying Common Lisp agent"
  homepage "https://github.com/lambda-symbolics/autolith"
  license "ISC"

  depends_on :macos
  depends_on "openssl@4"

  on_macos do
    on_arm do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.79.0/autolith-v0.79.0-arm64-darwin.tar.gz"
      sha256 "b1d8000a8a2f1c17da47eaaf5ba59f673da1823cc96efb977958028c2d42080a"
    end

    on_intel do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.79.0/autolith-v0.79.0-x86_64-darwin.tar.gz"
      sha256 "8c0fadf08b50a5c6b78d870a772555b17524997be5f4b5b69d688382ece363e8"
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
