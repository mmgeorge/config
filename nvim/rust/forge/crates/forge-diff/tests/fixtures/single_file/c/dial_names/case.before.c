struct dial { int id; const char *en; const char *fr; };

static const struct dial scales[] = {
    { 0, "Idle", "Arrêt" },
    { 1, "Warm", "Prechauffage" },
    { 2, "Hot", "Chauffage" },
};
