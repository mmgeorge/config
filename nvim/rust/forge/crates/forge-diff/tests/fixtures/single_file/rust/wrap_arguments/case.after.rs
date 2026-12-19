fn attach(recorder: &mut Recorder, session: Session) {
    recorder.connect(
        session.device(),
        session.sample_rate(),
    );
    recorder.arm(session.device());
}
