fun category(route: String): String = when {
    route.startsWith("BN") -> "Night bus"
    route.startsWith("B") -> "Bus"
    route.startsWith("T") -> "Tram"
    else -> "Other"
}
