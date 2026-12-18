interface Config {
  timeout: number
  retries: number
}

export function settings(input: Partial<Config>): Config {
  return {
    retries: 2,
    timeout: 5000,
    ...input,
  }
}
