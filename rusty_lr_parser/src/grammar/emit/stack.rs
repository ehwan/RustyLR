//! Stack operations for a reduction, in pop order. Keep the two reads
//! together even when the value is discarded but its location is live.
use proc_macro2::Ident;
#[cfg(feature = "certificate-data")]
use {crate::grammar::Grammar, proc_macro2::TokenStream, serde_json::Value};

pub(super) struct Input<'a> {
    pub index: usize,
    pub value: Option<(&'a Ident, Ident, bool)>,
    pub location: Option<Ident>,
}

pub(super) enum Slot {
    Push,
    Reuse,
    Append(Ident),
}

pub(super) struct Plan<'a> {
    pub inputs: Vec<Input<'a>>,
    pub slot: Slot,
    pub result: &'a Ident,
    pub conditional: bool,
}

impl<'a> Plan<'a> {
    // The driver already moved a unit's only child into location0.
    pub fn unit(&self) -> Option<&Input<'a>> {
        match self.inputs.as_slice() {
            [child] => Some(child),
            _ => None,
        }
    }

    pub fn pops(&self) -> &[Input<'a>] {
        match self.slot {
            Slot::Push => &self.inputs,
            Slot::Reuse | Slot::Append(_) => &self.inputs[..self.inputs.len() - 1],
        }
    }

    pub fn retained(&self) -> Option<&(&'a Ident, Ident, bool)> {
        match self.slot {
            Slot::Reuse => self.inputs.last()?.value.as_ref(),
            _ => None,
        }
    }
}

/// Local to one emission. No evidence is retained on Grammar.
#[derive(Default)]
pub(super) struct Capture {
    #[cfg(feature = "certificate-data")]
    accumulators: Vec<(usize, String)>,
    #[cfg(feature = "certificate-data")]
    pub entries: Vec<Value>,
}

#[cfg(feature = "certificate-data")]
impl Capture {
    pub fn record_layout(&mut self, lists: &super::list::Lists) {
        // The public grammar says Vec even when a private list uses a
        // count or integer fold. Record these types independently of reads.
        self.accumulators = lists
            .storage
            .iter()
            .map(|(&nt, acc)| (nt, Grammar::ruletype_key(&acc.ty, false).0))
            .collect();
    }

    pub fn finish(self, location: &TokenStream) -> Value {
        serde_json::json!({
            "location": location.to_string(),
            "accumulators": self.accumulators,
            "entries": self.entries
        })
    }
}

#[cfg(feature = "certificate-data")]
impl Plan<'_> {
    // Resolve the actual enum tags, including shared terminal/nonterminal
    // variants. Do not infer the accessor type from the grammar again.
    pub fn evidence(
        &self,
        rule: usize,
        variants: &[(Ident, TokenStream, bool)],
        location: &TokenStream,
    ) -> Value {
        use serde_json::json;
        let key = |tag: &Ident| {
            let (_, ty, boxed) = variants.iter().find(|(name, _, _)| name == tag).unwrap();
            // Match variant sharing and Early.storage at generic boundaries.
            Grammar::ruletype_key(ty, *boxed)
        };
        let location = (location.to_string(), false);
        let mut origins = Vec::new();
        let mut data = Vec::new();
        let mut locations = Vec::new();
        for (i, input) in self.inputs.iter().enumerate() {
            origins.push(input.index);
            let bind = input
                .value
                .as_ref()
                .map(|(tag, name, _)| (name.to_string(), key(tag)));
            data.push(json!({"bind": bind, "keep": i == self.pops().len()}));
            let span = input
                .location
                .as_ref()
                .map(|name| (name.to_string(), &location));
            locations.push(json!({"bind": span, "keep": false}));
        }
        json!({"rule": rule, "origins": origins, "plan": {
            "data": data, "locations": locations, "moved": self.unit().is_some(),
            "result": key(self.result), "conditional": self.conditional
        }})
    }
}
