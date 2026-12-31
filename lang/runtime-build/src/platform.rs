use std::process::Command;

/// An operating system and architecture that native artifacts can target.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub enum Platform {
    #[cfg_attr(feature = "serde", serde(rename = "x86_64-unknown-linux-gnu"))]
    X86_64Linux,
    #[cfg_attr(feature = "serde", serde(rename = "x86_64-apple-darwin"))]
    X86_64Macos,
    #[cfg_attr(feature = "serde", serde(rename = "aarch64-unknown-linux-gnu"))]
    Aarch64Linux,
    #[cfg_attr(feature = "serde", serde(rename = "aarch64-apple-darwin"))]
    Aarch64Macos,
}

impl Platform {
    const ALL: [Self; 4] =
        [Self::X86_64Linux, Self::X86_64Macos, Self::Aarch64Linux, Self::Aarch64Macos];

    pub fn triple(self) -> &'static str {
        match self {
            | Self::X86_64Linux => "x86_64-unknown-linux-gnu",
            | Self::X86_64Macos => "x86_64-apple-darwin",
            | Self::Aarch64Linux => "aarch64-unknown-linux-gnu",
            | Self::Aarch64Macos => "aarch64-apple-darwin",
        }
    }

    pub fn from_triple(triple: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|platform| platform.triple() == triple)
    }

    pub const fn is_linux(self) -> bool {
        matches!(self, Self::X86_64Linux | Self::Aarch64Linux)
    }

    pub const fn is_macos(self) -> bool {
        matches!(self, Self::X86_64Macos | Self::Aarch64Macos)
    }

    pub fn cc(self) -> Command {
        let mut command = Command::new("cc");
        match self {
            | Self::X86_64Macos => {
                command.args(["-arch", "x86_64"]);
            }
            | Self::Aarch64Macos => {
                command.args(["-arch", "arm64"]);
            }
            | Self::X86_64Linux => {
                command.arg("-m64");
            }
            | Self::Aarch64Linux => {}
        }
        command
    }

    pub fn relocatable_linker(self) -> Command {
        let mut command = self.cc();
        // The driver must see -r itself to suppress its default PIE mode.
        command.args(["-nostdlib", "-r"]);
        command
    }

    /// Start linking a program that runs on every system version that Rust supports.
    ///
    /// `cc` alone would require the version of the building machine.
    /// As for `rustc`, `MACOSX_DEPLOYMENT_TARGET` selects another version.
    pub fn executable_linker(self) -> Command {
        self.portable(self.cc())
    }

    pub(crate) fn portable(self, mut command: Command) -> Command {
        const VARIABLE: &str = "MACOSX_DEPLOYMENT_TARGET";
        if let Some(version) = self.oldest_macos()
            && std::env::var_os(VARIABLE).is_none()
        {
            command.env(VARIABLE, version);
        }
        command
    }

    const fn oldest_macos(self) -> Option<&'static str> {
        match self {
            | Self::X86_64Macos => Some("10.12"),
            | Self::Aarch64Macos => Some("11.0"),
            | Self::X86_64Linux | Self::Aarch64Linux => None,
        }
    }

    /// Drop unused runtime code and supply what the Rust standard library expects.
    pub fn executable_link_arguments(self) -> &'static [&'static str] {
        if self.is_macos() {
            &["-Wl,-dead_strip"]
        } else {
            &["-Wl,--gc-sections", "-ldl", "-lpthread", "-lm"]
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::NativeTool;

    /// The standard library inside a launcher supports the versions that `rustc` reports.
    #[test]
    fn programs_support_the_macos_versions_of_the_rust_toolchain() {
        for platform in Platform::ALL {
            let Some(version) = platform.oldest_macos() else { continue };
            let reported = NativeTool::Rustc
                .output(
                    Command::new("rustc")
                        .args(["--print", "deployment-target", "--target", platform.triple()])
                        .env_remove("MACOSX_DEPLOYMENT_TARGET"),
                )
                .unwrap();
            assert_eq!(reported.trim(), format!("MACOSX_DEPLOYMENT_TARGET={version}"));
        }
    }
}
