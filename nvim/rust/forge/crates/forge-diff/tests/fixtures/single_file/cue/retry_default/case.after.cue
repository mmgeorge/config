package workers

#Policy: {
    attempts: int & >=1 & <=9
    attempts: *5 | int
}
delivery: #Policy
preview: #Policy & {attempts: 3}
