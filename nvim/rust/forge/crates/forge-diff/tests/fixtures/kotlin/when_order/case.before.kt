fun category(route: String): String = when {
    route.startsWith("B") -> "Bus"
    route.startsWith("BN") -> "Night bus"
    route.startsWith("T") -> "Tram"
    else -> "Other"
}
