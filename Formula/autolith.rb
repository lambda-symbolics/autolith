class Autolith < Formula
  desc "Self-modifying Common Lisp agent"
  homepage "https://github.com/lambda-symbolics/autolith"
  license "ISC"

  depends_on :macos
  depends_on "openssl@4"

  on_macos do
    on_arm do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.74.0/autolith-v0.74.0-arm64-darwin.tar.gz"
      sha256 "0e8accbab4cadcf1a8ee186e43fe505e2bb4ce1f6dabad0bd7c3b4b71c08993a"
    end

    on_intel do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.74.0/autolith-v0.74.0-x86_64-darwin.tar.gz"
      sha256 "9905afb8878551814d153c109f0818772afb937cebcbff7d3a7227a6db65d1f5"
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
