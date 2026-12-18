final class Reader {
    var pending: (() -> Void)?
    var page = 0

    func bookmark(_ save: @escaping (Int) -> Void) {
        pending = {
            save(self.page)
        }
    }
}
