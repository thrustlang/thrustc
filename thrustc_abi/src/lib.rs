#[derive(Debug, Clone, Copy)]
pub enum SpecificABI {
    SystemV,
    NvidiaCuda,
    WebAssembly,

    None,
}

#[derive(Debug, Clone, Copy)]
pub struct ABIConfiguration {
    disable: bool,
    specific: SpecificABI,
}

impl ABIConfiguration {
    #[inline]
    pub fn new(disable: bool, specific: SpecificABI) -> Self {
        Self { disable, specific }
    }
}

impl ABIConfiguration {
    #[inline]
    pub fn set_disable(&mut self, disable: bool) {
        self.disable = disable;
    }

    #[inline]
    pub fn set_specific_abi(&mut self, specific: SpecificABI) {
        self.specific = specific;
    }
}

impl ABIConfiguration {
    #[inline]
    pub fn is_disable(&self) -> bool {
        self.disable
    }

    #[inline]
    pub fn get_specific_abi(&self) -> SpecificABI {
        self.specific
    }
}

impl SpecificABI {
    #[inline]
    pub fn is_system_v(&self) -> bool {
        matches!(self, Self::SystemV)
    }
}

impl SpecificABI {
    #[inline]
    pub fn is_none(&self) -> bool {
        matches!(self, Self::None)
    }
}
