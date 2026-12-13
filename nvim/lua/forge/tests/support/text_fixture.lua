local M = {}
function M.open()
  local child = vim.fn.jobstart({vim.v.progpath,"--embed","--headless","-u","NONE","-i","NONE","-n"},{rpc=true})
  assert(child>0)
  vim.rpcrequest(child,"nvim_ui_attach",100,32,{rgb=true})
  local fixture={child=child}
  function fixture.exec(code,arguments) return vim.rpcrequest(child,"nvim_exec_lua",code,arguments or {}) end
  function fixture.type(text) vim.rpcrequest(child,"nvim_input",text) end
  function fixture.text() return fixture.exec("return table.concat(vim.api.nvim_buf_get_lines(0,0,-1,false),'\\n')") end
  function fixture.wait(expected)
    assert(vim.wait(2500,function() return fixture.text()==expected end,10),vim.inspect({expected=expected,actual=fixture.text(),debug=fixture.exec("return {mode=vim.api.nvim_get_mode().mode,requests=#text_requests,errors=text_errors}")}))
  end
  function fixture.close() vim.fn.jobstop(child) end
  fixture.exec([[
    vim.opt.runtimepath:prepend(vim.fn.getcwd()..'/nvim')
    text_requests={}
    text_errors={}
    vim.notify=function(message) text_errors[#text_errors+1]=tostring(message) end
    package.loaded['forge.text.service']={
      initialize=function(_,callback) callback({profile='fixture',profile_revision='revision'}) end,
      correct=function(_,occurrence,_,callback)
        occurrence.profile={profile='fixture',profile_revision='revision'}
        text_requests[#text_requests+1]={occurrence=occurrence,callback=callback}
        local replacement=({recieve='receive',teh='the',i='I'})[occurrence.context.original]
        if not text_hold then vim.schedule(function()
          callback({decision=replacement and 'replace' or 'unchanged',occurrence=occurrence.id,
            original=occurrence.context.original,replacement=replacement,profile='fixture',profile_revision='revision'})
        end) end
      end,
    }
    require('forge').setup({text_correction={enabled=true},harper={enabled=false}})
    vim.bo.filetype='markdown'
  ]])
  return fixture
end

return M
