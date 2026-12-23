pub use forge_exchange::HostFileChange;

impl forge_exchange::FileChangeReservation for crate::session::checks::MutationReservation {
    fn recorded(&self) -> forge_exchange::error::Result<()> {
        self.recorded().map_err(Into::into)
    }
}
