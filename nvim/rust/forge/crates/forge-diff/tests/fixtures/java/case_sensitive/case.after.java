record Folder(String owner, String name) implements Comparable<Folder> {
    public int compareTo(Folder other) {
        int group = owner.compareToIgnoreCase(other.owner);
        return group != 0 ? group : name.compareTo(other.name);
    }
}
