class Autolith < Formula
  desc "Self-modifying Common Lisp agent"
  homepage "https://github.com/lambda-symbolics/autolith"
  license "ISC"

  depends_on :macos
  depends_on "openssl@4"

  on_macos do
    on_arm do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.85.2/autolith-v0.85.2-arm64-darwin.tar.gz"
      sha256 "14dd7f6f697e9d2808c24a967819f3576dfa763d6bf7af99bee64989a25ed7e6"
    end

    on_intel do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.85.2/autolith-v0.85.2-x86_64-darwin.tar.gz"
      sha256 "ac606c4842b4721f6b75a7f9059573aa1caed834fa8dcd73ded132d90d4ba0de"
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
