class Autolith < Formula
  desc "Self-modifying Common Lisp agent"
  homepage "https://github.com/lambda-symbolics/autolith"
  license "ISC"

  depends_on :macos
  depends_on "openssl@4"

  on_macos do
    on_arm do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.81.2/autolith-v0.81.2-arm64-darwin.tar.gz"
      sha256 "f3ebab157b9bf7a5c00e1720b91a5a83ec65dc43d3f9bc866984006a01ce8aa4"
    end

    on_intel do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.81.2/autolith-v0.81.2-x86_64-darwin.tar.gz"
      sha256 "bb827858bd3d3e3d250d71f9074fa290947346a4d1f0a4efd6fff79a6af9b7aa"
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
