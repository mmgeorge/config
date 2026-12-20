class Gallery {
    int selected;

    class Card {
        int selected;

        void dismiss() {
            this.selected = -1;
        }

        void clearHighlight() {
            this.selected = -1;
        }
    }
}
