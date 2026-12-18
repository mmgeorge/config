final class Reader {
    var pending: (() -> Void)?
    var page = 0

    func bookmark(_ save: @escaping (Int) -> Void) {
        pending = { [weak self] in
            guard let self else { return }
            save(self.page)
        }
    }
}
