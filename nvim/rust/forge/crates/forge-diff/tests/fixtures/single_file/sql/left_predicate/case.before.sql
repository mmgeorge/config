SELECT room.number, stay.guest
FROM rooms AS room
LEFT JOIN stays AS stay
    ON stay.room_id = room.id
WHERE stay.active = TRUE
ORDER BY room.number;
