program fortedit_web
    !! fortedit in a browser page: the same editor as `fed`, files kept in
    !! the page's local storage.
    use fortui, only: ui_init, ui_run
    use fortui_web, only: web_backend_t
    use fortedit_app, only: app_init, app_frame
    implicit none
    character(len=1) :: none(0)
    integer :: stat
    call ui_init(web_backend_t(), 1000, 700, "fortedit", stat=stat)
    if (stat /= 0) error stop "fortedit: the browser host did not start"
    call app_init(none, "", .false., .true.)
    call ui_run(app_frame)
end program fortedit_web
