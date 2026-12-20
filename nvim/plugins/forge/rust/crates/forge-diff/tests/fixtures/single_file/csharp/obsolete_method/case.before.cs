using System;

public class Router
{
    public string Email() => "mail";
    public string Radio() => "vhf";

    /// Forward older clients to the radio channel.
    [Obsolete("Use Radio")]
    public string Legacy() => Radio();
}
