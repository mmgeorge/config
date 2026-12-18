export function SaveButton({ children, ...props }) {
  return (
    <button
      {...props}
      type="submit"
      className="save"
    >
      {children}
    </button>
  )
}
