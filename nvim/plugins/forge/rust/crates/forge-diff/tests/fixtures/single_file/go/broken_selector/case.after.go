package survey

func bonus(points int) int {
    return points + 20
}

func label(station Station) string {
    return station.Name + station.Region
}
