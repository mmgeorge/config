pub use forge_exchange::HostFileChange;

impl forge_exchange::FileChangeReservation for crate::checks::MutationReservation {
    fn recorded(&self) -> crate::error::Result<()> {
        self.recorded()
    }
}
