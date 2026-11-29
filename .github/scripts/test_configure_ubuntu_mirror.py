import importlib.util
import tempfile
import unittest
from pathlib import Path


def load_module():
    script_path = Path(__file__).with_name("configure-ubuntu-mirror.py")
    spec = importlib.util.spec_from_file_location("configure_ubuntu_mirror", script_path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


class ConfigureUbuntuMirrorTest(unittest.TestCase):
    def test_prefers_first_healthy_mirror_and_writes_apt_network_conf(self) -> None:
        mod = load_module()
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "sources.list.d").mkdir()
            mirrors_txt = root / "apt-mirrors.txt"
            mirrors_txt.write_text("http://azure.archive.ubuntu.com/ubuntu/\n")
            ubuntu_sources = root / "sources.list.d" / "ubuntu.sources"
            ubuntu_sources.write_text(
                "Types: deb\nURIs: https://archive.ubuntu.com/ubuntu\nSuites: noble\n"
            )

            # Simulate azure healthy, archive degraded
            ranked = mod.configure(
                root,
                codename="noble",
                probe=lambda mirror, _c: "azure.archive.ubuntu.com" in mirror
                or "mirrors.edge.kernel.org" in mirror,
            )

            self.assertEqual(
                ranked,
                [
                    "http://azure.archive.ubuntu.com/ubuntu",
                    "https://mirrors.edge.kernel.org/ubuntu",
                    "https://archive.ubuntu.com/ubuntu",
                ],
            )
            self.assertEqual(mirrors_txt.read_text(), "\n".join(ranked) + "\n")
            self.assertIn("URIs: http://azure.archive.ubuntu.com/ubuntu", ubuntu_sources.read_text())

            conf = (root / "apt.conf.d" / "99ci-network").read_text()
            self.assertIn('Acquire::ForceIPv4 "true";', conf)
            self.assertIn('Acquire::By-Hash "yes";', conf)
            self.assertIn('Acquire::Retries "3";', conf)

    def test_fails_over_when_azure_is_unreachable(self) -> None:
        mod = load_module()
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            mirrors_txt = root / "apt-mirrors.txt"
            mirrors_txt.write_text("https://archive.ubuntu.com/ubuntu\n")
            sources_list = root / "sources.list"
            sources_list.write_text("deb http://azure.archive.ubuntu.com/ubuntu noble main\n")

            # Simulate azure failing DNS while kernel.org is healthy
            ranked = mod.configure(
                root,
                codename="noble",
                probe=lambda mirror, _c: "mirrors.edge.kernel.org" in mirror,
            )

            self.assertEqual(ranked[0], "https://mirrors.edge.kernel.org/ubuntu")
            self.assertIn(
                "deb https://mirrors.edge.kernel.org/ubuntu noble main",
                sources_list.read_text(),
            )
            self.assertEqual(mirrors_txt.read_text().splitlines()[0], "https://mirrors.edge.kernel.org/ubuntu")

    def test_preserves_order_when_all_probes_fail(self) -> None:
        mod = load_module()
        ranked = mod.rank_mirrors(codename="noble", probe=lambda _m, _c: False)
        self.assertEqual(ranked, list(mod.CANDIDATE_MIRRORS))


if __name__ == "__main__":
    unittest.main()
