class Autolith < Formula
  desc "Self-modifying Common Lisp agent"
  homepage "https://github.com/lambda-symbolics/autolith"
  license "ISC"

  depends_on :macos
  depends_on "openssl@4"

  on_macos do
    on_arm do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.85.1/autolith-v0.85.1-arm64-darwin.tar.gz"
      sha256 "681de42bc016fc82ec3e702da9381f6de41e9240b7b88e549a418aad918d94aa"
    end

    on_intel do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.85.1/autolith-v0.85.1-x86_64-darwin.tar.gz"
      sha256 "2b51613b8cd186fc827ccef4bbe827cfdb89a3904bca3fb486fa40ae7b65e332"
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
