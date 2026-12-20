class Track(val title: String)
class Playlist(val title: String, val tracks: List<Track>)

fun Playlist.heading(): String = with(tracks.first()) {
    val heading = this@heading.title.uppercase()
    val first = title.lowercase()
    "$heading: $first"
}
