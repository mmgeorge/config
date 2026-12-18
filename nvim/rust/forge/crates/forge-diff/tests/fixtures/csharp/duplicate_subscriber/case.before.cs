using System;

class TimerPanel
{
    public event Action? Updated;
    public void Connect(Action refresh, Action log)
    {
        Updated += refresh;
        Updated += refresh;
        Updated += log;
    }
}
