export function SaveButton({ children, ...props }) {
  return (
    <button
      type="submit"
      {...props}
      className="save"
    >
      {children}
    </button>
  )
}
