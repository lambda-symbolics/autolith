class Autolith < Formula
  desc "Self-modifying Common Lisp agent"
  homepage "https://github.com/lambda-symbolics/autolith"
  license "ISC"

  depends_on :macos
  depends_on "openssl@4"

  on_macos do
    on_arm do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.73.3/autolith-v0.73.3-arm64-darwin.tar.gz"
      sha256 "2cece71b78eebf1bb69c896e3336ba51281c96b8488166cb8043eec95998b5b3"
    end

    on_intel do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.73.3/autolith-v0.73.3-x86_64-darwin.tar.gz"
      sha256 "4f9c66301039dd24f9f5fdc53c13e9233b29dbca3ca9ba4c36370b806fe8ca6b"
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
