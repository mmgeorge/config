function Get-GreetingTemplate {
    param([string]$User)
    @"
Welcome, $User.
The console is ready.
"@
}
