-- Docs: https://www.superlogical.com/rex/docs/customize/config
-- Apply changes: `rex config reload`. List actions: `rex -C {client} actions`.

rex.bind('cmd+shift+n', 'pane.split', { direction = 'right' })
rex.bind('cmd+n', 'pane.split', { direction = 'down' })
rex.bind('cmd+ctrl+=', 'pane.balance')
rex.bind('cmd+z', 'pane.zoom')
rex.bind('cmd+shift+k', 'session.switch')
rex.bind('cmd+]', 'session.next')
rex.bind('cmd+[', 'session.previous')
for key, dir in pairs({ h = 'left', j = 'down', k = 'up', l = 'right' }) do
  rex.bind(('cmd+%s'):format(key), 'pane.focus', { direction = dir, wrap = false })
  -- `amount` is a percentage of the split.
  rex.bind(('cmd+%s'):format(dir), 'pane.resize', { direction = dir, amount = 1 })
end

-- Opens the pane's scrollback in Nvim, in a split below.
rex.bind('cmd+/', function(ctx)
  local cmd = ("rex capture -b %s --trim --unwrap | nvim + '+set buftype=nofile' -")
    :format(ctx.block_id)
  assert(rex.session.new_split({
    anchor_id = ctx.block_id,
    direction = 'vertical',
    side = 'after',
    focus = true,
    layout = rex.layout.block({
      flavor = 'com.superlogical.terminal.shell',
      options = { command = { 'sh', '-c', cmd } },
    }),
  }))
  return true
end)

-- The app stores these settings: run this from the command palette, on each Mac. The theme is
-- separate, as each import adds a copy: Settings › Themes › Import Theme › ghostty.theme.
rex.action({
  name = 'apply_settings',
  title = 'Apply Settings from init.lua',
  run = function()
    local settings = {
      -- Else the black theme hides which tab is selected.
      ['client.setting.interface.appearance.tint'] = { value = false },
      ['client.setting.interface.panes.headers'] = { value = 'hidden' },
      ['client.setting.terminal.typography.font'] = { value = 'Menlo' },
      ['client.setting.terminal.typography.style'] = { value = 'Regular' },
      ['client.setting.terminal.typography.size'] = { value = 14 },
      ['client.setting.terminal.advanced_fonts.ligatures'] = { value = false },
      ['client.setting.terminal.colors.contrast'] = { value = false },
      ['client.setting.terminal.cursor.style'] = { value = 'block' },
      ['client.setting.terminal.keyboard.option'] = { value = 'sends_alt' },
    }
    for name, args in pairs(settings) do
      rex.client.queue(name, args)
    end
  end,
})
