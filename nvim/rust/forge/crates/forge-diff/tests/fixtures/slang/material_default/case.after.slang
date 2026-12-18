struct Surface {
    float gloss;
    float opacity;
    __init(float alpha) {
        gloss = 0.75;
        opacity = alpha;
    }
    __init(float alpha, float shine) {
        gloss = shine;
        opacity = alpha;
    }
}
