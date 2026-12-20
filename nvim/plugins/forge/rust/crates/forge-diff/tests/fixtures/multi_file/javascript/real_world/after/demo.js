import { Catalogue } from "./catalogue.js"
import { LoanRegistry, intake } from "./registry.js"
import { journalPages, makeDeskReport, manifest } from "./reports.js"

const catalogue = new Catalogue()
const registry = new LoanRegistry(catalogue)
const reports = makeDeskReport({ locale: "fr-FR" })

const works = [
  {
    accession: "PA-1932-014",
    title: "Étude en bleu",
    artist: "Noémie Brun",
    medium: "oil",
    gallery: "Cour nord",
    valueCents: 12_500_000,
  },
  {
    accession: "PH-1987-209",
    title: "雪の朝",
    artist: "山本 菫",
    medium: "photograph",
    gallery: "Studio 4",
    valueCents: 870_000,
  },
  {
    accession: "PA-1932-015",
    title: "Étude en vert",
    artist: "Noémie Brun",
    medium: "watercolour",
    gallery: "Cour nord",
    valueCents: 2_400_000,
  },
]

for (const work of works) catalogue.registerArtwork(work)
catalogue.registerInstitution({
  code: "LUM",
  name: "Musée de la Lumière",
  city: "Lyon",
  contact: "Élise Chen",
  accreditedUntil: "2028-01-31",
})
catalogue.registerInstitution({
  code: "KST",
  name: "Kunsthaus am See",
  city: "Zürich",
  contact: "Léo Müller",
  accreditedUntil: "2027-12-31",
})

async function* requests() {
  const touring = {
    exhibition: "Lumière d’hiver",
    partner: "LUM",
    start: "2027-02-01",
    end: "2027-03-15",
    conditions: { humidity: 48, temperature: 20, lux: 45 },
  }
  for (const { accession } of catalogue.search("Étude")) {
    yield { ...touring, accession }
  }
  yield {
    ...touring,
    accession: "PH-1987-209",
    exhibition: "Wintermorgen",
    partner: "KST",
  }
  yield {
    ...touring,
    accession: "PA-1932-015",
    partner: "KST",
    conditions: { ...touring.conditions, lux: 100 },
  }
}

const approved = []
for await (const { position, loan, concerns, error } of intake(registry, requests())) {
  if (error) {
    console.error(`Request ${position}`, error)
  } else if (concerns.length) {
    console.warn(reports.label(loan), concerns)
  } else {
    approved.push(registry.approve(loan.id, "Amara Reed"))
  }
}

console.table([...manifest(registry, "LUM")])
for (const { id } of approved) {
  registry.dispatch(id, {
    date: "2027-02-01",
    examiner: "Inez Silva",
    notes: "Crate sealed in the presence of the courier",
  })
}

console.table([...reports.exposure(registry)])
console.table([...reports.reminders(registry, "2027-03-12")])

const [painting, drawing, photograph] = approved
registry.receive(painting.id, {
  date: "2027-03-15",
  examiner: "Inez Silva",
  damage: ["Small dent on frame"],
})
registry.receive(drawing.id, { date: "2027-03-15", examiner: "Inez Silva" })
console.table([...reports.conservationQueue(registry)])
registry.release(painting.id, {
  date: "2027-03-16",
  conservator: "François Roy",
  decision: "Frame repaired and work cleared for display",
})

console.table([...reports.reminders(registry, "2027-03-17")])
registry.receive(photograph.id, { date: "2027-03-18", examiner: "Inez Silva" })
for await (const { after, rows } of journalPages(registry.history(), 5)) {
  console.log(`Journal through event ${after}`)
  console.table(rows)
}
