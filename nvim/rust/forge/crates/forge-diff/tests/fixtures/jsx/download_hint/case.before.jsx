export function ExportLink({ file }) {
  return (
    <a href={file.url} download={file.name}>
      <span lang="fr">Télécharger le plan</span>
      <small>{file.name}</small>
    </a>
  )
}
