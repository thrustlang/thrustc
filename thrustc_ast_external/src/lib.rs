use serde::Serialize;
use thrustc_attributes::ThrustAttributes;
use thrustc_code_location::Span;
use thrustc_typesystem::Type;

#[cfg(feature = "fuzz")]
use arbitrary::Arbitrary;

#[cfg_attr(feature = "fuzz", derive(Arbitrary))]
#[derive(Debug, Clone, Serialize)]
pub struct ExternalSymbol {
    name: String,
    signature: ExternalSymbolSignature,
    variant: ExternalSymbolVariant,
}

impl ExternalSymbol {
    #[inline]
    pub fn new(
        name: String,
        signature: ExternalSymbolSignature,
        variant: ExternalSymbolVariant,
    ) -> Self {
        Self {
            name,
            signature,
            variant,
        }
    }
}

impl ExternalSymbol {
    #[inline]
    pub fn get_name(&self) -> &str {
        &self.name
    }

    #[inline]
    pub fn get_signature(&self) -> &ExternalSymbolSignature {
        &self.signature
    }

    #[inline]
    pub fn get_variant(&self) -> &ExternalSymbolVariant {
        &self.variant
    }
}

impl ExternalSymbol {
    #[inline]
    pub fn get_mut_name(&mut self) -> &mut String {
        &mut self.name
    }

    #[inline]
    pub fn get_mut_signature(&mut self) -> &mut ExternalSymbolSignature {
        &mut self.signature
    }

    #[inline]
    pub fn get_mut_variant(&mut self) -> &mut ExternalSymbolVariant {
        &mut self.variant
    }
}

impl ExternalSymbol {
    #[inline]
    pub fn set_name(&mut self, name: String) {
        self.name = name;
    }

    #[inline]
    pub fn set_signature(&mut self, signature: ExternalSymbolSignature) {
        self.signature = signature;
    }

    #[inline]
    pub fn set_variant(&mut self, variant: ExternalSymbolVariant) {
        self.variant = variant;
    }
}

#[cfg_attr(feature = "fuzz", derive(Arbitrary))]
#[derive(Debug, PartialEq, Eq, Clone, Copy, Serialize)]
pub enum ExternalSymbolVariant {
    Function,
    CompilerIntrinsic,
    Constant,
    Static,
    Struct,
    Enum,
    CustomType,
    Unavailable,
}

#[cfg_attr(feature = "fuzz", derive(Arbitrary))]
#[derive(Debug, Clone, Serialize)]
pub enum ExternalSymbolSignature {
    Function {
        kind: Type,
        invalid_kind: Type,
        parameters: Vec<(Type, Span)>,
        attributes: ThrustAttributes,
        span: Span,
    },
    CompilerIntrinsic {
        kind: Type,
        invalid_kind: Type,
        parameters: Vec<(Type, Span)>,
        attributes: ThrustAttributes,
        span: Span,
    },
    Constant {
        kind: Type,
        invalid_kind: Type,
        attributes: ThrustAttributes,
        span: Span,
    },
    Static {
        kind: Type,
        invalid_kind: Type,
        attributes: ThrustAttributes,
        span: Span,
    },
    Struct {
        kind: Type,
        invalid_kind: Type,
        span: Span,
    },
    Enum {
        kind: Type,
        invalid_kind: Type,
        span: Span,
    },
    CustomType {
        kind: Type,
        invalid_kind: Type,
        attributes: ThrustAttributes,
        span: Span,
    },
    Unavailable {
        kind: Type,
        span: Span,
    },
}
