SELECT clinic_id,
       COUNT(patient_id) AS patients,
       COUNT(*) AS visits
FROM appointments
WHERE attended = TRUE
GROUP BY clinic_id;
