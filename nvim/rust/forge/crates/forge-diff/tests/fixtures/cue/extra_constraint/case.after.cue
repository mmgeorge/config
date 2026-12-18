package queues

#Queue: {
    workers: int & >=1 & <=64
    burst: int & >=0
}
production: #Queue
staging: #Queue & {workers: <=16}
