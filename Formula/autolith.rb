class Autolith < Formula
  desc "Self-modifying Common Lisp agent"
  homepage "https://github.com/lambda-symbolics/autolith"
  license "ISC"

  depends_on :macos

  on_macos do
    on_arm do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.72.2/autolith-v0.72.2-arm64-darwin.tar.gz"
      sha256 "a5f390c04d3e8cf2768d5fb9ca86c817cfe6a2cb750bea658ec67fb591fafa8f"
    end

    on_intel do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.72.2/autolith-v0.72.2-x86_64-darwin.tar.gz"
      sha256 "75816b616cc8de92f3cbbd397c803c980c6a1b1ed1177aada639dbabce30e3a4"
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
      ~/.local/share/autolith. Update this installation with
      `brew upgrade autolith`. Do not run `autolith update`, which
      installs a separate copy outside the Homebrew prefix.
    EOS
  end

  test do
    assert_match "Usage:", shell_output("#{bin}/autolith update --help")
  end
end
