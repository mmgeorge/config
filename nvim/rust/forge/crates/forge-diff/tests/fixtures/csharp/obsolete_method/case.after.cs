using System;

public class Router
{
    /// Forward older clients to the radio channel.
    [Obsolete("Use Radio")]
    public string Legacy() => Radio();

    public string Email() => "mail";
    public string Radio() => "vhf";
}
