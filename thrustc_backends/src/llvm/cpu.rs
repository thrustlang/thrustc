/*

    Copyright (C) 2026  Stevens Benavides

    This program is free software: you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation, either version 3 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program.  If not, see <https://www.gnu.org/licenses/>.

*/

use std::collections::HashSet;

#[derive(Debug)]
pub struct LLVMTargetCPU {
    target_cpu: String,
    target_cpu_features: String,
    target_cpu_configured: bool,
    target_cpu_features_configured: bool,
}

impl LLVMTargetCPU {
    #[inline]
    pub fn new(target_cpu: String, target_cpu_features: String) -> Self {
        Self {
            target_cpu,
            target_cpu_features,
            target_cpu_configured: false,
            target_cpu_features_configured: false,
        }
    }
}

impl LLVMTargetCPU {
    #[inline]
    pub fn get_cpu_name(&self) -> &str {
        &self.target_cpu
    }

    #[inline]
    pub fn get_cpu_features(&self) -> &str {
        &self.target_cpu_features
    }
}

impl LLVMTargetCPU {
    #[inline]
    pub fn is_cpu_configured(&self) -> bool {
        self.target_cpu_configured
    }

    #[inline]
    pub fn is_cpu_features_configured(&self) -> bool {
        self.target_cpu_features_configured
    }
}

impl LLVMTargetCPU {
    #[inline]
    pub fn get_mut_cpu_name(&mut self) -> &mut String {
        &mut self.target_cpu
    }

    #[inline]
    pub fn get_mut_cpu_features(&mut self) -> &mut String {
        &mut self.target_cpu_features
    }
}

impl LLVMTargetCPU {
    #[inline]
    pub fn set_cpu_name(&mut self, name: String) {
        self.target_cpu = name;
        self.target_cpu_configured = true;
    }

    #[inline]
    pub fn set_cpu_features(&mut self, features: String) {
        self.target_cpu_features = features;
        self.target_cpu_features_configured = true;
    }
}

impl LLVMTargetCPU {
    #[inline]
    pub fn disable_cpu_all_features(&mut self) {
        self.target_cpu_features = "".into();
        self.target_cpu_features_configured = true;
    }
}

impl LLVMTargetCPU {
    pub fn remove_cpu_features(&mut self, blacklist: Vec<&str>) {
        self.target_cpu_features_configured = true;

        if self.target_cpu_features.is_empty() {
            return;
        }

        let mut kept: Vec<String> = Vec::with_capacity(self.target_cpu_features.len());
        let mut changed: HashSet<&str> = HashSet::with_capacity(blacklist.len());
        let features: Vec<&str> = self.target_cpu_features.split(',').collect();

        for feat in features.iter() {
            let name: &str = &feat[1..];

            if blacklist.contains(&name) {
                kept.push(format!("-{}", name));
                changed.insert(name);
            } else {
                kept.push((*feat).into());
            }
        }

        for supposed_to_be_replaced in blacklist.iter() {
            if !changed.contains(supposed_to_be_replaced) {
                thrustc_logging::print_warning(
                    thrustc_logging::LoggingType::Warning,
                    &format!(
                        "Unable to remove '{}' as a cpu feature, it doesn't exist or match differently.",
                        supposed_to_be_replaced
                    ),
                );
            }
        }

        self.target_cpu_features = kept.join(",");
    }

    pub fn add_cpu_features(&mut self, blacklist: Vec<&str>) {
        self.target_cpu_features_configured = true;

        if self.target_cpu_features.is_empty() {
            return;
        }

        let mut kept: Vec<String> = Vec::with_capacity(self.target_cpu_features.len());
        let mut changed: HashSet<&str> = HashSet::with_capacity(blacklist.len());

        let features: Vec<&str> = self.target_cpu_features.split(',').collect();

        for feat in features.iter() {
            let name: &str = &feat[1..];

            if blacklist.contains(&name) {
                kept.push(format!("+{}", name));
                changed.insert(name);
            } else {
                kept.push((*feat).into());
            }
        }

        for supposed_to_be_replaced in blacklist.iter() {
            if !changed.contains(supposed_to_be_replaced) {
                thrustc_logging::print_warning(
                    thrustc_logging::LoggingType::Warning,
                    &format!(
                        "Unable to add '{}' as a cpu feature, it doesn't exist or match differently.",
                        supposed_to_be_replaced
                    ),
                );
            }
        }

        self.target_cpu_features = kept.join(",");
    }
}
