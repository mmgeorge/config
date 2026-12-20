class Gallery {
    int selected;

    class Card {
        int selected;

        void dismiss() {
            Gallery.this.selected = -1;
        }

        void clearHighlight() {
            this.selected = -1;
        }
    }
}
