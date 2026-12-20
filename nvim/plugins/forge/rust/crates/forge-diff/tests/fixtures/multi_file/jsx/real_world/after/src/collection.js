/** Objects due to leave the collection for the winter exhibition. */
export const collection = [
  {
    accession: "PA-1932-014",
    title: "Étude en bleu",
    artist: "Noémie Brun",
    gallery: "Cour nord",
    packing: { kind: "frame", width: 85, height: 104 },
    needsReview: false,
  },
  {
    accession: "PA-1932-015",
    title: "Étude en vert",
    artist: "Noémie Brun",
    gallery: "Cour nord",
    packing: { kind: "frame", width: 84, height: 103 },
    needsReview: true,
  },
  {
    accession: "PH-1987-209",
    title: "雪の朝",
    artist: "山本 菫",
    gallery: "Studio 4",
    packing: { kind: "portfolio", sleeve: "A3", count: 2 },
    needsReview: false,
  },
  {
    accession: "PH-1987-210",
    title: "雪の夕暮れ",
    artist: "山本 菫",
    gallery: "Studio 4",
    packing: { kind: "portfolio", sleeve: "A3", count: 4 },
    needsReview: true,
  },
]

/** Match names, galleries, titles and accession codes across accented searches. */
export function matches(work, query) {
  /** Ignore combining accents and case in the search index. */
  function fold(text) {
    return text.normalize("NFD").replace(/\p{Mark}/gu, "").toLocaleLowerCase("fr")
  }

  const term = fold(query.trim())
  return [work.title, work.artist, work.gallery, work.accession].some(value => fold(value).includes(term))
}

/** Start with the first work selected and no signed packing slips. */
export function initialize(collection) {
  return {
    current: collection[0]?.accession ?? null,
    packed: new Set(),
    approved: new Set(collection.filter(work => !work.needsReview).map(work => work.accession)),
    notes: new Map(),
  }
}
