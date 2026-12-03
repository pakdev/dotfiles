import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[1]
CHEZMOI = shutil.which("chezmoi")


class MigrationTests(unittest.TestCase):
    def test_platforms_and_optional_plugin(self):
        self.assertIsNotNone(CHEZMOI, "Install chezmoi before running this check")
        for platform in ("darwin", "linux"):
            for plugin_installed in (False, True):
                with self.subTest(platform=platform, plugin=plugin_installed):
                    self.check_migration(platform, plugin_installed)

    def check_migration(self, platform, plugin_installed):
        with tempfile.TemporaryDirectory() as temporary:
            home = Path(temporary) / "home"
            home.mkdir()
            config = Path(temporary) / "chezmoi.toml"
            env = dict(os.environ, HOME=str(home))
            command = [
                CHEZMOI, "--source", str(ROOT), "--working-tree", str(ROOT),
                "--destination", str(home), "--config", str(config),
                "--persistent-state", str(Path(temporary) / "state.boltdb"),
                "--override-data", json.dumps({"chezmoi": {"os": platform}}),
                "--no-tty",
            ]

            def run(*arguments):
                return subprocess.check_output(command + list(arguments), env=env, text=True)

            herdr = home / ".config/herdr-app"
            (herdr / "layouts").mkdir(parents=True)
            (herdr / "mods").mkdir()
            runtime = herdr / "view.json"
            runtime.write_text('{"local": true}\n')
            shipped = herdr / "layouts/shipped.json"
            shipped.write_text('{"shipped": true}\n')
            plugin = home / ".config/opencode/plugins/orca-opencode-status-tui/tui.js"
            if plugin_installed:
                plugin.parent.mkdir(parents=True)
                plugin.write_text("// local plugin\n")

            run("init", "--config-path", str(config))
            self.assertTrue(config.is_file())
            run("apply", "--force")
            run("verify")
            self.assertEqual((home / ".config").stat().st_mode & 0o777, 0o700)

            for template in (ROOT / "chezmoi").rglob("symlink_*.tmpl"):
                relative = template.relative_to(ROOT / "chezmoi")
                parts = [p.removeprefix("private_").replace("dot_", ".", 1)
                         for p in relative.parts[:-1]]
                parts.append(relative.name.removeprefix("symlink_").removesuffix(".tmpl"))
                if parts[-1].startswith("dot_"):
                    parts[-1] = "." + parts[-1][4:]
                linux_only = parts[:1] == [".config"] and parts[-1] in {
                    "cosmic", "niri", "waybar", "wpaperd", "fuzzel", "swaylock",
                } or parts == [".local", "bin", "lock-screen"]
                if linux_only and platform != "linux":
                    self.assertFalse((home / Path(*parts)).exists())
                    continue
                target = home / Path(*parts)
                self.assertTrue(target.is_symlink(), str(target))
                self.assertTrue(target.exists(), str(target))
                self.assertTrue(target.resolve().is_relative_to(ROOT), str(target))

            for directory in (herdr, herdr / "layouts", herdr / "mods"):
                self.assertTrue(directory.is_dir())
                self.assertFalse(directory.is_symlink())
            self.assertEqual(runtime.read_text(), '{"local": true}\n')
            self.assertEqual(shipped.read_text(), '{"shipped": true}\n')
            self.assertFalse((herdr / "data").exists())
            self.assertTrue(os.access(herdr / "bin/shepherdr", os.X_OK))

            mac_config = home / ".config/git/macos.gitconfig"
            helpers = subprocess.run(
                ["git", "config", "--file", str(home / ".gitconfig"), "--includes",
                 "--get-all", "credential.helper"], env=env, text=True, capture_output=True,
            )
            if platform == "darwin":
                self.assertTrue(mac_config.is_file())
                manager = Path("/usr/local/share/gcm-core/git-credential-manager")
                expected = str(manager) if manager.exists() else "osxkeychain"
                self.assertEqual(helpers.returncode, 0, helpers.stderr)
                self.assertEqual(helpers.stdout.splitlines(), ["", expected])
            else:
                self.assertFalse(mac_config.exists())
                self.assertEqual(helpers.returncode, 1, helpers.stderr)
                self.assertEqual(helpers.stdout, "")

            tui = json.loads((home / ".config/opencode/tui.json").read_text())
            self.assertTrue(tui["scroll_acceleration"]["enabled"])
            if plugin_installed:
                self.assertEqual(tui["plugin"], [plugin.as_uri()])
            else:
                self.assertNotIn("plugin", tui)


if __name__ == "__main__":
    unittest.main()
