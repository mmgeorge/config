package gateway

#Listener: {
    port: int & >=1 & <=65535
    secure: bool
}
ingress: #Listener & {
    port: 8443
    secure: true
}
monitor: #Listener & {
    port: 9090
    secure: false
}
