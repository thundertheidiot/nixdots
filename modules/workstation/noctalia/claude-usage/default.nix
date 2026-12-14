{
  id = "thunder/claude-usage";
  description = "Claude plan usage in the bar, every albedo plan limit in a panel";
  plugin_api = 53;
  widget = [ ./usage.luau ];
  panel = [
    {
      id = "usage-panel";
      file = ./panel.luau;
      width = 340;
      height = "content";
      max_height = 560;
      placement = "attached";
      open_near_click = true;
      dismiss_on_outside_click = false;
    }
  ];
}
