mod digital {
    pub fn cutoff() -> u16 { 900 }
    pub fn resonance() -> u16 { 16 }
    pub fn taps() -> u16 { 32 }
}

mod analog {
    pub fn cutoff() -> u16 { 850 }
    pub fn resonance() -> u16 { 12 }
}

fn default_cutoff() -> u16 { analog::cutoff() }
