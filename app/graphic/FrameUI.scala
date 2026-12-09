
package graphic

import sysop.{ConfigOP, FileOP}
import son.SoundManager
import web.{HttpService, ServerEnginer}
import info.DebT

import java.awt.{BorderLayout, Dimension, GridLayout, SystemTray, TrayIcon}
import java.awt.TrayIcon.MessageType
import java.awt.event.{WindowAdapter, WindowEvent}
import javax.swing.*
import javax.swing.border.EmptyBorder
import scala.util.control.NonFatal

object FrameUI:

  private var frame: JFrame = _
  private var trayIcon: TrayIcon = _

  private val applicationTitle = "Finance and Economy"

  def start(): Unit =
    SwingUtilities.invokeLater(() =>
      createWindow()
    )

  private def createWindow(): Unit =

    if frame != null then
      frame.setVisible(true)
      frame.toFront()
      return

    val config = ConfigOP.config

    frame = new JFrame(applicationTitle)

    frame.setDefaultCloseOperation(WindowConstants.DO_NOTHING_ON_CLOSE)
    frame.setSize(config.window.width, config.window.height)
    frame.setMinimumSize(new Dimension(900, 600))
    frame.setLocationRelativeTo(null)
    frame.setResizable(config.window.resizable)

    val tabs = new JTabbedPane()

    tabs.addTab("Login", loginPanel())
    tabs.addTab("Dashboard", dashboardPanel())
    tabs.addTab("Configuration", configurationPanel())
    tabs.addTab("Graphics", graphicsPanel())
    tabs.addTab("Graphics Options", graphicsOptionsPanel())
    tabs.addTab("User", userPanel())

    frame.add(tabs, BorderLayout.CENTER)

    frame.addWindowListener(new WindowAdapter:
      override def windowClosing(event: WindowEvent): Unit =
        shutdown()
    )

    initializeNotifications()

    frame.setVisible(true)

    DebT.info("Graphical interface initialized.")

  private def createPanel(title: String): JPanel =
    val panel = new JPanel()
    panel.setLayout(new BorderLayout(10, 10))
    panel.setBorder(new EmptyBorder(20, 20, 20, 20))

    val heading = new JLabel(title)
    heading.setFont(heading.getFont.deriveFont(20.0f))

    panel.add(heading, BorderLayout.NORTH)
    panel

  private def loginPanel(): JPanel =

    val panel = createPanel("User Login")

    val form = new JPanel(new GridLayout(3, 2, 10, 10))

    val username = new JTextField()
    val password = new JPasswordField()

    form.add(new JLabel("Username"))
    form.add(username)

    form.add(new JLabel("Password"))
    form.add(password)

    val login = new JButton("Login")

    form.add(new JLabel())
    form.add(login)

    login.addActionListener(_ =>
      password.setText("")

      JOptionPane.showMessageDialog(
        frame,
        "Authentication service is not connected.",
        "Login unavailable",
        JOptionPane.WARNING_MESSAGE
      )
    )

    panel.add(form, BorderLayout.CENTER)
    panel

  private def dashboardPanel(): JPanel =

    val panel = createPanel("Financial Dashboard")

    val information = new JPanel(new GridLayout(3, 1, 10, 15))

    information.add(new JLabel("Balance: Database connection required."))
    information.add(new JLabel("Income: Database connection required."))
    information.add(new JLabel("Expenses: Database connection required."))

    panel.add(information, BorderLayout.CENTER)
    panel

  private def configurationPanel(): JPanel =

    val panel = createPanel("Application Configuration")

    val config = ConfigOP.config

    val information = new JPanel(new GridLayout(0, 2, 10, 10))

    information.add(new JLabel("Application"))
    information.add(new JLabel(config.app.name))

    information.add(new JLabel("Version"))
    information.add(new JLabel(config.app.version))

    information.add(new JLabel("Language"))
    information.add(new JLabel(config.app.language))

    information.add(new JLabel("Window Width"))
    information.add(new JLabel(config.window.width.toString))

    information.add(new JLabel("Window Height"))
    information.add(new JLabel(config.window.height.toString))

    information.add(new JLabel("TCP Server"))
    information.add(new JLabel(
      if ServerEnginer.isRunning then "Running" else "Stopped"
    ))

    information.add(new JLabel("HTTP Server"))
    information.add(new JLabel(
      if HttpService.isRunning then "Running" else "Stopped"
    ))

    panel.add(information, BorderLayout.CENTER)
    panel

  private def graphicsPanel(): JPanel =

    val panel = createPanel("Financial Graphics")

    val information = new JLabel(
      "Charts will be displayed here when financial data is connected."
    )

    panel.add(information, BorderLayout.CENTER)
    panel

  private def graphicsOptionsPanel(): JPanel =

    val panel = createPanel("Graphics Options")

    val options = new JPanel(new GridLayout(0, 2, 10, 10))

    val grid = new JCheckBox("Display chart grid", true)
    val legend = new JCheckBox("Display chart legend", true)

    options.add(grid)
    options.add(legend)

    panel.add(options, BorderLayout.CENTER)
    panel

  private def userPanel(): JPanel =

    val panel = createPanel("User Information")

    val information = new JPanel(new GridLayout(0, 1, 10, 10))

    information.add(new JLabel("User profile"))
    information.add(new JLabel("Authentication: Not configured"))
    information.add(new JLabel("Session: No active user"))

    panel.add(information, BorderLayout.CENTER)
    panel

  private def initializeNotifications(): Unit =

    if !SystemTray.isSupported then
      DebT.warn("Windows notification tray is unavailable.")
      return

    try
      val tray = SystemTray.getSystemTray()

      val image = new java.awt.image.BufferedImage(
        16,
        16,
        java.awt.image.BufferedImage.TYPE_INT_ARGB
      )

      val icon = new TrayIcon(image, applicationTitle)

      icon.setImageAutoSize(true)

      tray.add(icon)

      trayIcon = icon

    catch
      case NonFatal(ex) =>
        DebT.error("Notification initialization failed.", ex)

  def notify(
              title: String,
              message: String,
              messageType: MessageType = MessageType.INFO
            ): Unit =

    SwingUtilities.invokeLater(() =>
      if trayIcon != null then
        trayIcon.displayMessage(
          title.take(80),
          message.take(200),
          messageType
        )
      else if frame != null then
        JOptionPane.showMessageDialog(
          frame,
          message,
          title,
          JOptionPane.INFORMATION_MESSAGE
        )
    )

  private def shutdown(): Unit =

    val confirmation = JOptionPane.showConfirmDialog(
      frame,
      "Close Finance and Economy?",
      "Application shutdown",
      JOptionPane.YES_NO_OPTION
    )

    if confirmation != JOptionPane.YES_OPTION then return

    try
      SoundManager.shutdown()

      HttpService.stop()
      ServerEnginer.stop()

      DebT.info("Application shutdown completed.")

    catch
      case NonFatal(ex) =>
        DebT.error("Application shutdown encountered an error.", ex)

    finally
      if trayIcon != null && SystemTray.isSupported then
        SystemTray.getSystemTray().remove(trayIcon)

      frame.dispose()
      frame = null
