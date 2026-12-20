package backup

#Archive: {
    media: "disk" | *"tape"
    copies: int & >=1
}
daily: #Archive & {copies: 2}
urgent: #Archive & {media: "disk", copies: 1}
