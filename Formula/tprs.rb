class Tprs < Formula
  desc "Map source trees, declarations, dependencies and token counts"
  homepage "https://github.com/bionicles/tree_plus"
  version "2.0.0-alpha.1"
  license any_of: ["MIT", "Apache-2.0"]

  on_macos do
    depends_on arch: :arm64
    url "https://github.com/bionicles/tree_plus/releases/download/v2.0.0-alpha.1/tree_plus-v2.0.0-alpha.1-aarch64-apple-darwin.tar.gz"
    sha256 "b77cab6a9c6a26c739c8fc3f5aa14a4218a43a6b95311f645b8018b220965a4c"
  end

  on_linux do
    depends_on arch: :x86_64
    url "https://github.com/bionicles/tree_plus/releases/download/v2.0.0-alpha.1/tree_plus-v2.0.0-alpha.1-x86_64-unknown-linux-gnu.tar.gz"
    sha256 "403fd09766ec138eda276ea131a9f80d709ddb68768ec775cbf313aca717a98f"
  end

  def install
    bin.install "tprs"
  end

  test do
    (testpath/"probe.rs").write("pub fn explore() {}\n")
    assert_match "explore", shell_output("#{bin}/tprs --find explore probe.rs")
    assert_equal version.to_s, shell_output("#{bin}/tprs --version").strip
  end
end
