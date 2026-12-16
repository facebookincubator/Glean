/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 * All rights reserved.
 *
 * This source code is licensed under the BSD-style license found in the
 * LICENSE file in the root directory of this source tree.
 */

use std::fs::File;
use std::path::Component;
use std::path::Path;
use std::path::PathBuf;

use anyhow::Context;
use anyhow::Result;
use anyhow::bail;

/// Repository-relative path prefixes whose documents are not converted.
/// The default excludes nothing.
#[derive(Debug, Default)]
pub struct ExcludedPaths(Vec<PathBuf>);

impl ExcludedPaths {
    /// Reads a JSON array of nonempty repository-relative path prefixes.
    pub fn read(path: &Path) -> Result<Self> {
        let file = File::open(path)
            .with_context(|| format!("cannot read exclusions {}", path.display()))?;
        let prefixes: Vec<String> = serde_json::from_reader(file)
            .with_context(|| format!("cannot parse exclusions {}", path.display()))?;
        // Configured roots use slash syntax, regardless of how documents spell filenames.
        if !prefixes
            .iter()
            .all(|prefix| !prefix.contains(['\\', '\0']) && is_repo_relative(Path::new(prefix)))
        {
            bail!("expected nonempty repository-relative exclusion prefixes");
        }
        Ok(Self(prefixes.into_iter().map(PathBuf::from).collect()))
    }

    pub fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    /// Whether `path`, as written to facts, falls under an excluded prefix.
    /// Paths we can't classify are not excluded.
    pub fn contains(&self, path: &str) -> bool {
        if path.contains('\0') {
            return false;
        }
        // Match `./` paths without changing the path written to facts.
        let path = Path::new(path);
        let path = path.strip_prefix(".").unwrap_or(path);
        is_repo_relative(path) && self.0.iter().any(|prefix| path.starts_with(prefix))
    }
}

fn is_repo_relative(path: &Path) -> bool {
    // On Linux, a backslash is part of the filename, not a separator.
    path.file_name().is_some()
        && path
            .components()
            .all(|part| matches!(part, Component::Normal(_)))
}
