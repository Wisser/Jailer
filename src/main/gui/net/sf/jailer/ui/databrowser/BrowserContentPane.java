/*
 * Copyright 2007 - 2026 Ralf Wisser.
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *      http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package net.sf.jailer.ui.databrowser;

import java.awt.BasicStroke;
import java.awt.BorderLayout;
import java.awt.CardLayout;
import java.awt.Dialog;
import java.awt.Color;
import java.awt.Component;
import java.awt.Cursor;
import java.awt.Dimension;
import java.awt.Font;
import java.awt.Frame;
import java.awt.GradientPaint;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.GridBagConstraints;
import java.awt.Insets;
import java.awt.Point;
import java.awt.Rectangle;
import java.awt.RenderingHints;
import java.awt.Shape;
import java.awt.Window;
import java.awt.event.ActionEvent;
import java.awt.event.ActionListener;
import java.awt.event.InputEvent;
import java.awt.event.ItemEvent;
import java.awt.event.ItemListener;
import java.awt.event.KeyEvent;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.awt.event.MouseListener;
import java.awt.event.MouseMotionAdapter;
import java.awt.event.MouseMotionListener;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import java.awt.event.WindowFocusListener;
import java.beans.PropertyChangeEvent;
import java.beans.PropertyChangeListener;
import java.io.BufferedReader;
import java.io.File;
import java.io.FileWriter;
import java.io.IOException;
import java.io.InputStream;
import java.io.PrintWriter;
import java.io.Reader;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.sql.Blob;
import java.sql.Clob;
import java.sql.Connection;
import java.sql.ResultSet;
import java.sql.ResultSetMetaData;
import java.sql.SQLException;
import java.sql.SQLXML;
import java.sql.Timestamp;
import java.sql.Types;
import java.text.NumberFormat;
import java.text.SimpleDateFormat;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.Collections;
import java.util.Comparator;
import java.util.Date;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Set;
import java.util.Stack;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.WeakHashMap;
import java.util.concurrent.PriorityBlockingQueue;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.BiFunction;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.function.Supplier;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.zip.ZipEntry;
import java.util.zip.ZipInputStream;

import javax.swing.AbstractAction;
import javax.swing.Action;
import javax.swing.ActionMap;
import javax.swing.BorderFactory;
import javax.swing.DefaultCellEditor;
import javax.swing.DefaultComboBoxModel;
import javax.swing.Icon;
import javax.swing.ImageIcon;
import javax.swing.InputMap;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JCheckBoxMenuItem;
import javax.swing.JComboBox;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JFrame;
import javax.swing.JInternalFrame;
import javax.swing.JLabel;
import javax.swing.JList;
import javax.swing.JMenu;
import javax.swing.JMenuItem;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JPopupMenu;
import javax.swing.JScrollBar;
import javax.swing.JScrollPane;
import javax.swing.JSeparator;
import javax.swing.JTable;
import javax.swing.JTextField;
import javax.swing.JToggleButton;
import javax.swing.JTree;
import javax.swing.JViewport;
import javax.swing.KeyStroke;
import javax.swing.ListCellRenderer;
import javax.swing.RowSorter;
import javax.swing.RowSorter.SortKey;
import javax.swing.SortOrder;
import javax.swing.SwingConstants;
import javax.swing.SwingUtilities;
import javax.swing.Timer;
import javax.swing.UIManager;
import javax.swing.border.Border;
import javax.swing.border.LineBorder;
import javax.swing.event.DocumentEvent;
import javax.swing.event.DocumentListener;
import javax.swing.event.ListSelectionEvent;
import javax.swing.event.ListSelectionListener;
import javax.swing.event.PopupMenuEvent;
import javax.swing.event.PopupMenuListener;
import javax.swing.event.RowSorterEvent;
import javax.swing.event.RowSorterListener;
import javax.swing.event.TreeSelectionEvent;
import javax.swing.event.TreeSelectionListener;
import javax.swing.plaf.basic.BasicInternalFrameUI;
import javax.swing.table.DefaultTableCellRenderer;
import javax.swing.table.DefaultTableModel;
import javax.swing.table.JTableHeader;
import javax.swing.table.TableCellRenderer;
import javax.swing.table.TableColumn;
import javax.swing.table.TableColumnModel;
import javax.swing.table.TableModel;
import javax.swing.table.TableRowSorter;
import javax.swing.tree.DefaultMutableTreeNode;
import javax.swing.tree.DefaultTreeCellRenderer;
import javax.swing.tree.DefaultTreeModel;

import net.coderazzi.filters.gui.AutoChoices;
import net.coderazzi.filters.gui.TableFilterHeader;
import net.sf.jailer.ExecutionContext;
import net.sf.jailer.configuration.Configuration;
import net.sf.jailer.database.InlineViewStyle;
import net.sf.jailer.database.Session;
import net.sf.jailer.database.Session.AbstractResultSetReader;
import net.sf.jailer.database.SqlException;
import net.sf.jailer.datamodel.Association;
import net.sf.jailer.datamodel.Cardinality;
import net.sf.jailer.datamodel.Column;
import net.sf.jailer.datamodel.DataModel;
import net.sf.jailer.datamodel.PrimaryKey;
import net.sf.jailer.datamodel.RestrictionDefinition;
import net.sf.jailer.datamodel.RowIdSupport;
import net.sf.jailer.datamodel.Table;
import net.sf.jailer.extractionmodel.ExtractionModel;
import net.sf.jailer.extractionmodel.SubjectLimitDefinition;
import net.sf.jailer.modelbuilder.JDBCMetaDataBasedModelElementFinder;
import net.sf.jailer.modelbuilder.MemorizedResultSet.MemorizedResultSetMetaData;
import net.sf.jailer.subsetting.ScriptFormat;
import net.sf.jailer.ui.Colors;
import net.sf.jailer.ui.DataModelManager;
import net.sf.jailer.ui.DbConnectionDialog;
import net.sf.jailer.ui.Environment;
import net.sf.jailer.ui.ExtendetCopyPanel;
import net.sf.jailer.ui.ExtractionModelFrame;
import net.sf.jailer.ui.JComboBox2;
import net.sf.jailer.ui.QueryBuilderDialog;
import net.sf.jailer.ui.QueryBuilderDialog.Relationship;
import net.sf.jailer.ui.SessionForUI;
import net.sf.jailer.ui.StringSearchPanel;
import net.sf.jailer.ui.UIUtil;
import net.sf.jailer.ui.UIUtil.PLAF;
import net.sf.jailer.ui.UIUtil.PlafAware;
import net.sf.jailer.ui.databrowser.DBConditionEditor.RSyntaxTextArea;
import net.sf.jailer.ui.databrowser.Desktop.FindClosureContext;
import net.sf.jailer.ui.databrowser.Desktop.RowBrowser;
import net.sf.jailer.ui.databrowser.Desktop.RowToRowLink;
import net.sf.jailer.ui.databrowser.Desktop.RunnableWithPriority;
import net.sf.jailer.ui.databrowser.RowCounter.RowCount;
import net.sf.jailer.ui.databrowser.compare.CompareDialog;
import net.sf.jailer.ui.databrowser.compare.CompareTabs;
import net.sf.jailer.ui.databrowser.compare.CompareWithConnection;
import net.sf.jailer.ui.databrowser.compare.RowComparison;
import net.sf.jailer.ui.databrowser.lob.BlobLengthPlaceholder;
import net.sf.jailer.ui.databrowser.lob.LobCellValue;
import net.sf.jailer.ui.databrowser.lob.LobContent;
import net.sf.jailer.ui.databrowser.lob.LobContentSupport;
import net.sf.jailer.ui.databrowser.lob.LobContentType;
import net.sf.jailer.ui.databrowser.lob.LobReader;
import net.sf.jailer.ui.databrowser.lob.LobRetrievalCallback;
import net.sf.jailer.ui.databrowser.lob.LobTypeDetector;
import net.sf.jailer.ui.databrowser.lob.LobViewerPanel;
import net.sf.jailer.ui.databrowser.metadata.MDTable;
import net.sf.jailer.ui.databrowser.metadata.MetaDataSource;
import net.sf.jailer.ui.databrowser.sqlconsole.ColumnsTable;
import net.sf.jailer.ui.databrowser.sqlconsole.SQLConsole;
import net.sf.jailer.ui.databrowser.sqlconsole.PivotIcon;
import net.sf.jailer.ui.databrowser.sqlconsole.SQLConsolePivotPanel;
import net.sf.jailer.ui.databrowser.whereconditioneditor.WhereConditionEditorPanel;
import net.sf.jailer.ui.progress.RetainedEntityGraphs;
import net.sf.jailer.ui.progress.RowOriginContext;
import net.sf.jailer.ui.progress.RowOriginPath;
import net.sf.jailer.ui.scrollmenu.JScrollC2Menu;
import net.sf.jailer.ui.scrollmenu.JScrollMenu;
import net.sf.jailer.ui.scrollmenu.JScrollPopupMenu;
import net.sf.jailer.ui.syntaxtextarea.BasicFormatterImpl;
import net.sf.jailer.ui.util.AnimationController;
import net.sf.jailer.ui.util.ConcurrentTaskControl;
import net.sf.jailer.ui.util.CsvOptionsDialog;
import net.sf.jailer.ui.util.LightBorderSmallButton;
import net.sf.jailer.ui.util.SmallButton;
import net.sf.jailer.ui.util.UISettings;
import net.sf.jailer.util.CancellationException;
import net.sf.jailer.util.CancellationHandler;
import net.sf.jailer.util.CellContentConverter;
import net.sf.jailer.util.CellContentConverter.PObjectWrapper;
import net.sf.jailer.util.LogUtil;
import net.sf.jailer.util.Pair;
import net.sf.jailer.util.Quoting;
import net.sf.jailer.util.SqlUtil;

/**
 * Content UI of a row browser frame (as {@link JInternalFrame}s). Contains a
 * table for rendering rows.
 *
 * @author Ralf Wisser
 */
@SuppressWarnings("serial")
public abstract class BrowserContentPane extends javax.swing.JPanel implements PlafAware {

	private final class RowTableRowSorter extends TableRowSorter<TableModel> {
		private final int defaultSortColumn;

		private RowTableRowSorter(TableModel model, int defaultSortColumn) {
			super(model);
			this.defaultSortColumn = defaultSortColumn;
		}

		@Override
		protected boolean useToString(int column) {
			return false;
		}

		@Override
		public List<? extends SortKey> getSortKeys() {
			if (dontPaintSortIcon) {
				return new ArrayList<SortKey>();
			}
		    return super.getSortKeys();
		}

		@Override
		public void toggleSortOrder(int column) {
		}

		public void doToggleSortOrder(int column) {
			if (association != null && association.isInsertDestinationBeforeSource()) {
				if (!useInheritedBlockNumbers) {
					return;
				}
			}
			ignoreSortKey = false;
			boolean toggled = false;
		    List<? extends SortKey> sortKeys = getSortKeys();
		    if (sortKeys.size() > 0) {
		        if (sortKeys.get(0).getColumn() == column && sortKeys.get(0).getSortOrder() == SortOrder.DESCENDING) {
		            List<SortKey> sk = new ArrayList<SortKey>();
		            if (defaultSortColumn >= 0) {
		            	sk.add(new SortKey(defaultSortColumn, SortOrder.ASCENDING));
		            }
					setSortKeys(sk);
		            toggled = true;
		        }
		    }
		    if (!toggled) {
		    	super.toggleSortOrder(column);
		    }
			UIUtil.invokeLater(new Runnable() {
				@Override
				public void run() {
					sortChildren();
					jLayeredPane2.repaint();
				}
			});
		}

		@Override
		public Comparator<?> getComparator(int n) {
			List<? extends SortKey> sortKeys = super.getSortKeys();
			final boolean desc = sortKeys.size() > 0 && sortKeys.get(0).getSortOrder() == SortOrder.DESCENDING;

			return new Comparator<Object>() {
				@SuppressWarnings("unchecked")
				@Override
				public int compare(Object o1, Object o2) {
					RowSorter pSorter = null;
					RowSorter ppSorter = null;
					RowBrowser pb = getParentBrowser();
					if (pb != null) {
						if (pb.browserContentPane != null) {
							if (pb.browserContentPane.rowsTable != null) {
								pSorter = pb.browserContentPane.rowsTable.getRowSorter();
								if (pb.browserContentPane.getParentBrowser() != null) {
									if (pb.browserContentPane.getParentBrowser().browserContentPane != null) {
										if (pb.browserContentPane.getParentBrowser().browserContentPane.rowsTable != null) {
											ppSorter = pb.browserContentPane.getParentBrowser().browserContentPane.rowsTable.getRowSorter();
										}
									}
								}
							}
						}
					}
					if (o1 instanceof TableModelItem && o2 instanceof TableModelItem) {
						if (useInheritedBlockNumbers && !ignoreSortKey) {
							double b1 = ((TableModelItem) o1).inheritedBlockNumber;
							double b2 = ((TableModelItem) o2).inheritedBlockNumber;

							if (ppSorter != null) {
								double b;
								b = b1 < ppSorter.getModelRowCount()? ppSorter.convertRowIndexToView((int) b1) : -1;
								if (b < 0) {
									b = b1 + Integer.MAX_VALUE / 2;
								}
								b1 = b;
								b = b2 < ppSorter.getModelRowCount()? ppSorter.convertRowIndexToView((int) b2) : -1;
								if (b < 0) {
									b = b2 + Integer.MAX_VALUE / 2;
								}
								b2 = b;
							}
							if (b1 != b2) {
								return (int) ((b1 - b2) * (desc? -1 : 1));
							}
						} else {
							int b1 = ((TableModelItem) o1).blockNr;
							int b2 = ((TableModelItem) o2).blockNr;

							if (pSorter != null) {
								int b;
								b = b1 < pSorter.getModelRowCount()? pSorter.convertRowIndexToView(b1) : -1;
								if (b < 0) {
									b = b1 + Integer.MAX_VALUE / 2;
								}
								b1 = b;
								b = b2 < pSorter.getModelRowCount()? pSorter.convertRowIndexToView(b2) : -1;
								if (b < 0) {
									b = b2 + Integer.MAX_VALUE / 2;
								}
								b2 = b;
							}
							if (b1 != b2) {
								return (b1 - b2) * (desc? -1 : 1);
							}
						}
					}

					if (ignoreSortKey) {
						return 0;
					}

					if (o1 instanceof TableModelItem) {
						o1 = ((TableModelItem) o1).value;
					}
					if (o2 instanceof TableModelItem) {
						o2 = ((TableModelItem) o2).value;
					}
					if (o1 == UIUtil.NULL) {
						o1 = null;
					}
					if (o2 == UIUtil.NULL) {
						o2 = null;
					}
					if (o1 == null && o2 == null) {
						return 0;
					}
					if (o1 == null) {
						return 1;
					}
					if (o2 == null) {
						return -1;
					}
					if (o1.getClass().equals(o2.getClass())) {
						if (o1 instanceof String) {
							return ((String) o1).compareToIgnoreCase((String) o2);
						}
						if (o1 instanceof Comparable<?>) {
							return ((Comparable<Object>) o1).compareTo(o2);
						}
						return 0;
					}
					return o1.getClass().getName().compareTo(o2.getClass().getName());
				}
			};
		}
	}
	/**
	 * Concurrently loads rows.
	 */
	public class LoadJob implements RunnableWithPriority {
		private List<Row> rows = Collections.synchronizedList(new ArrayList<Row>());
		private Throwable exception;
		private boolean isCanceled;
		private final int limit;
		private final String andCond;
		private final boolean selectDistinct;
		private boolean finished;
		private final ResultSet inputResultSet;
		private Session theSession;
		private final Boolean forceAdjustRows;
		public boolean closureLimitExceeded = false;

		public LoadJob(int limit, String andCond, boolean selectDistinct) {
			this.andCond = andCond;
			this.selectDistinct = selectDistinct;
			this.inputResultSet = null;
			synchronized (this) {
				this.limit = limit;
				finished = false;
				isCanceled = false;
				this.forceAdjustRows = Desktop.forceAdjustRows;
			}
		}

		private LoadJob(ResultSet inputResultSet, int limit) {
			this.andCond = "";
			this.selectDistinct = false;
			this.inputResultSet = inputResultSet;
			synchronized (this) {
				this.limit = limit;
				finished = false;
				isCanceled = false;
				this.forceAdjustRows = Desktop.forceAdjustRows;
			}
		}

		private boolean reconnectIfConnectionIsInvalid(boolean updateMode) {
			try {
				if (inputResultSet == null) {
					if (!session.getConnection().isValid(8)) {
						if (updateMode) {
							UIUtil.invokeLater(new Runnable() {
								@Override
								public void run() {
									loadingLabel.setText("reconnecting...");
								}
							});
						}
						session.reconnect();
						return true;
					}
				}
			} catch (Throwable t) {
				// ignore
			}
			return false;
		}

		@Override
		public void run() {
			int l;
			synchronized (this) {
				theSession = session;
				l = limit;
				if (isCanceled) {
					CancellationHandler.reset(this);
					return;
				}
			}

			boolean reconnectAndRetry = false;

			rowCountCache.clear();
//			rowColumnTypes.clear();
			try {
				reloadRows(inputResultSet, andCond, rows, this, l + 1, selectDistinct);
				CancellationHandler.checkForCancellation(this);
				synchronized (this) {
					finished = true;
				}
			} catch (SQLException e) {
				reconnectAndRetry = true;
			} catch (CancellationException e) {
				Session._log.info("cancelled");
				CancellationHandler.reset(this);
				return;
			} catch (Throwable e) {
				reconnectAndRetry = true;
			}

			if (reconnectAndRetry) {
				rowCountCache.clear();
				boolean reconnected = reconnectIfConnectionIsInvalid(true);
				try {
					if (reconnected) {
						session.getMetaData(); // fail-fast
					}
					reloadRows(inputResultSet, andCond, rows, this, l + 1, selectDistinct);
					CancellationHandler.checkForCancellation(this);
					synchronized (this) {
						finished = true;
					}
				} catch (SQLException e) {
					synchronized (rows) {
						exception = e;
					}
				} catch (CancellationException e) {
					Session._log.info("cancelled");
					CancellationHandler.reset(this);
					return;
				} catch (Throwable e) {
					synchronized (rows) {
						exception = e;
					}
				}
			}

			if (!finished) {
				reconnectIfConnectionIsInvalid(false);
			}
			if (exception != null && (browserContentCellEditor == null || browserContentCellEditor.getColumnTypes().length == 0)) {
				try {
					browserContentCellEditor = BrowserContentCellEditor.forTable(table, rowIdSupport, session);
					onContentCellEditorCreated(browserContentCellEditor);
				} catch (Throwable t) {
					// the rows could not be loaded either, which has been reported already
					Session._log.info("cell editor could not be created", t);
				}
			}
			CancellationHandler.reset(this);
			UIUtil.invokeLater(new Runnable() {
				@Override
				public void run() {
					Boolean oldForceAdjustRows = Desktop.forceAdjustRows;
					try	{
						Desktop.forceAdjustRows = forceAdjustRows;
						Throwable e;
						int l;
						boolean limitExceeded = false;
						synchronized (rows) {
							e = exception;
							l = limit;
							while (rows.size() > limit) {
								limitExceeded = true;
								rows.remove(rows.size() - 1);
							}
							isCanceled = true; // done
							sortRowsByParentViewIndex();
						}
						if (e != null) {
							updateMode("error", null);
							propagateErrorState(BrowserContentPane.this);
							unhide();
							if (theSession == null || !theSession.isDown()) {
								if (e instanceof SqlException && ((SqlException) e).sqlStatement != null && UIUtil.suspectQuery != null) {
									if (((SqlException) e).sqlStatement.replaceAll("\\s", "").contains(UIUtil.suspectQuery.replaceAll("\\s", ""))) {
										LogUtil.warn(e);
										UIUtil.suspectQuery = null;
									}
								}
								errorMessageTextArea.setText(e.getMessage());
								errorMessageTextArea.setToolTipText(UIUtil.toHTML(UIUtil.lineWrap(e.getMessage(), 100).toString(), 120));
								errorMessageTextArea.setCaretPosition(0);
								UIUtil.initToolTip(errorMessageTextArea);
								if (shouldShowLoadErrors()) {
									SQLException sqlException = null;
									if (e instanceof SqlException && e.getCause() != null && e.getCause() instanceof SQLException) {
										sqlException = (SQLException) e.getCause();
									}
									if (sqlException != null && sqlException.getMessage() != null && sqlException.getMessage().trim().length() > 0) {
										currentErrorDetail = e;
										errorDetailsButton.setVisible(true);
										errorMessageTextArea.setText(sqlException.getMessage());
										errorMessageTextArea.setToolTipText(UIUtil.toHTML(UIUtil.lineWrap(e.getMessage(), 100).toString(), 120));
										if (e instanceof SqlException) {
											String sqlStatement = ((SqlException) e).sqlStatement;
											if (sqlStatement != null && sqlStatement.trim().length() > 0) {
												String HR = "(!insHorizontRulHere!)";
												String sql = HR
														+ new BasicFormatterImpl().format(sqlStatement);
												errorMessageTextArea.setToolTipText(
														UIUtil.toHTML(UIUtil.lineWrap(sqlException.getMessage().trim(), 100).toString()
																+ UIUtil.LINE_SEPARATOR + sql, 120).replace(HR, "<hr>"));
											}
										}
										errorMessageTextArea.setCaretPosition(0);
									} else if (!showingLoadErrorNow) {
										if (getRowBrowser() != null && getRowBrowser().internalFrame != null && getRowBrowser().internalFrame.isVisible()) {
											try {
												showingLoadErrorNow = true;
												UIUtil.showException(BrowserContentPane.this, "Error", e);
											} finally {
												showingLoadErrorNow = false;
											}
										}
									}
								}
							} else {
								theSession = null;
							}
						} else {
							long prevHash = 0;
							for (Row r: BrowserContentPane.this.rows) {
								try {
									for (Object v: r.values) {
										if (v != null) {
											prevHash = 2 * prevHash + v.hashCode();
										}
									}
								} catch (RuntimeException e1) {
									// ignore
								}
							}
							onContentChange(new ArrayList<Row>(), false);
							BrowserContentPane.this.rows.clear();
							BrowserContentPane.this.rows.addAll(rows);
							updateTableModel(l, limitExceeded, closureLimitExceeded);
							long currentHash = 0;
							for (Row r: rows) {
								try {
									for (Object v: r.values) {
										if (v != null) {
											currentHash = 2 * currentHash + v.hashCode();
										}
									}
								} catch (RuntimeException e1) {
									// ignore
								}
							}
							setPendingState(false, true);
							onContentChange(rows, true); // rows.isEmpty() || currentHash != prevHash || rows.size() != prevSize || !prevIDs.equals(currentIDs) || rows.size() != currentIDs.size());
							updateMode("table", null);
							if (BrowserContentPane.this.association == null && (andCond == null || andCond.trim().isEmpty())) {
								updateERCounts(table, limitExceeded || BrowserContentPane.this.getQueryBuilderDialog() == null // SQL Console
										, rows.size());
							}

							if (reloadAction != null) {
								reloadAction.run();
							}
						}
						++currentEditState;
						afterReload();
					} finally {
						Desktop.forceAdjustRows = oldForceAdjustRows;
					}
				}

				private void propagateErrorState(BrowserContentPane browserContentPane) {
					browserContentPane.getChildBrowsers().forEach(cb -> {
						cb.browserContentPane.loadingLabel.setText("Error loading \"" + Quoting.staticUnquote(table.getName()) + "\"");
						propagateErrorState(cb.browserContentPane);
					});
				}
			});
		}

		protected void sortRowsByParentViewIndex() {
			// inherit from child-ancestor
			RowBrowser rb = getRowBrowser();
			Map<Row, Row> parentRow = new HashMap<Row, Row>();
			Set<Integer> distinctParentRowModelIndex = new HashSet<Integer>();
			Set<Row> singleBlockRows = new HashSet<Row>();
			synchronized (getMonitorForFindClosure()) {
				if (rb != null && rb.browserContentPane != null && rb.parent != null && rb.association != null && rb.rowToRowLinks != null && rb.association.isInsertDestinationBeforeSource()) {
					for (RowToRowLink l: rb.rowToRowLinks) {
						if (!parentRow.containsKey(l.childRow)) {
							parentRow.put(l.childRow, l.parentRow);
							distinctParentRowModelIndex.add(l.parentRow.getParentModelIndex());
						} else {
							singleBlockRows.add(l.childRow);
						}
					}
				}
			}

			useInheritedBlockNumbers = false;

			if (rb != null && rb.parent != null && rb.parent.browserContentPane != null && rb.parent.browserContentPane.rowsTable != null) {
				final RowSorter<? extends TableModel> parentSorter = rb.parent.browserContentPane.rowsTable.getRowSorter();
				Comparator<Row> comparator = new Comparator<Row>() {
					@Override
					public int compare(Row a, Row b) {
						int avi = a.getParentModelIndex();
						if (avi >= 0 && avi < parentSorter.getModelRowCount()) {
							avi = parentSorter.convertRowIndexToView(avi);
						}
						int bvi = b.getParentModelIndex();
						if (bvi >= 0 && avi < parentSorter.getModelRowCount()) {
							bvi = parentSorter.convertRowIndexToView(bvi);
						}
						return avi - bvi;
					}
				};
				Collections.sort(rows, comparator);
				if (!parentRow.isEmpty() && singleBlockRows.isEmpty() && distinctParentRowModelIndex.size() < parentRow.size() && !rb.parent.browserContentPane.useInheritedBlockNumbers) {
					useInheritedBlockNumbers = true;
					for (Row row: rows) {
						Row pRow = parentRow.get(row);
						if (pRow != null) {
							row.setInheritedParentModelIndex(pRow.getParentModelIndex());
						}
					}
				}
			}
		}

		public synchronized void cancel() {
			if (isCanceled) {
				return;
			}
			isCanceled = true;
			if (finished) {
				return;
			}
			CancellationHandler.cancelSilently(this);
		}

		public synchronized void checkCancellation() {
			CancellationHandler.checkForCancellation(this);
		}

		@Override
		public int getPriority() {
			return 100;
		}
	}

	private Runnable reloadAction;

	/**
	 * Registers a reload action to be executed whenever this pane reloads its data.
	 * Multiple actions can be registered; they will all be executed in order.
	 *
	 * @param runnable the action to register
	 */
	public void setOnReloadAction(final Runnable runnable) {
		if (reloadAction == null) {
			reloadAction = runnable;
		} else {
			final Runnable prevReloadAction = reloadAction;
			reloadAction = new Runnable() {
				@Override
				public void run() {
					prevReloadAction.run();
					runnable.run();
				}
			};
		}
	}

	private void updateERCounts(Table table, boolean isLowerBound, int numRowsRead) {
		MetaDataSource metaDataSource = getMetaDataSource();
		if (metaDataSource != null && metaDataSource.isInitialized()) {
			MDTable mdTable = metaDataSource.toMDTable(table);
			if (mdTable != null) {
				if (isLowerBound) {
					if (mdTable.getEstimatedRowCount() != null && mdTable.getEstimatedRowCount() >= numRowsRead) {
						return;
					}
				}
				if (mdTable.getSchema() != null) {
					if (mdTable.getSchema().setEST(mdTable, numRowsRead, isLowerBound)) {
						forceRepaint();
					}
				}
			}
		}
	}

	/**
	 * Current LoadJob.
	 */
	private LoadJob currentLoadJob;

	/**
	 * Table to read rows from.
	 */
	public Table table;

	/**
	 * The data model.
	 */
	private final DataModel dataModel;

	/**
	 * The execution context.
	 */
	protected final ExecutionContext executionContext;

	/**
	 * {@link RowIdSupport} for data model.
	 */
	private RowIdSupport rowIdSupport;

	/**
	 * {@link Association} with parent row, or <code>null</code>.
	 */
	Association association;

	/**
	 * Rows to render.
	 */
	public List<Row> rows = new ArrayList<Row>();

	/**
	 * Column types of rows.
	 */
	public List<Integer> rowColumnTypes = new ArrayList<Integer>();

	/**
	 * For in-place editing.
	 */
	public BrowserContentCellEditor browserContentCellEditor = new BrowserContentCellEditor(new int[0], new String[0], null);

	/**
	 * Cache for association row count.
	 */
	private final Map<Pair<String, Association>, Pair<RowCount, Long>> rowCountCache =
			Collections.synchronizedMap(new HashMap<Pair<String,Association>, Pair<RowCount, Long>>());

	private final long MAX_ROWCOUNTCACHE_RETENTION_TIME = 5 * 60 * 1000L;

	/**
	 * Number of non-distinct rows;
	 */
	private int noNonDistinctRows;

	/**
	 * Number of distinct rows;
	 */
	private int noDistinctRows;

	/**
	 * Indexes of primary key columns.
	 */
	protected Set<Integer> pkColumns = new HashSet<Integer>();

	/**
	 * Indexes of foreign key columns.
	 */
	private Set<Integer> fkColumns = new HashSet<Integer>();

	/**
	 * Indexes of primary key columns (SQL console).
	 */
	protected Set<Integer> pkColumnsConsole = new HashSet<Integer>();

	/**
	 * Indexes of foreign key columns (SQL console).
	 */
	private Set<Integer> fkColumnsConsole = new HashSet<Integer>();

	/**
	 * Edit mode?
	 */
	private boolean isEditMode = false;

	/**
	 * To be shown as "Detail..." in error view.
	 */
	private Throwable currentErrorDetail;

	/**
	 * DB session.
	 */
	private Session session;

	private int currentRowSelection = -1;

	/**
	 * Sets the currently selected row index.
	 *
	 * @param currentRowSelection the row index to select, or -1 for no selection
	 */
	public void setCurrentRowSelection(int currentRowSelection) {
		this.currentRowSelection = currentRowSelection;
	}

	/**
	 * Returns the currently selected row index.
	 *
	 * @return the selected row index, or -1 if no row is selected
	 */
	public int getCurrentRowSelection() {
		return currentRowSelection;
	}

	List<Row> parentRows;
	private JComponent singleRowDetailsView;
	/**
	 * Says in the header of the single row view that the row belongs to the subset. Created after
	 * {@link #initComponents()}, since its container is generated.
	 */
	private JLabel rowInSubsetLabel;
	private MouseListener rowTableListener;
	private TempClosureListener tempClosureListener = new TempClosureListener();
	protected MouseAdapter additionalMouseAdapter;
	private int initialRowHeight;
	private boolean useInheritedBlockNumbers;
	boolean ignoreSortKey = false;
	private boolean blockNumbersIgnored;
	public final FullTextSearchPanel fullTextSearchPanel;

	public static class RowsClosure {
		Set<Pair<BrowserContentPane, Row>> currentClosure = Collections.synchronizedSet(new HashSet<Pair<BrowserContentPane, Row>>());
		Set<Pair<BrowserContentPane, String>> currentClosureRowIDs = new HashSet<Pair<BrowserContentPane, String>>();
		Set<String> currentClosureRootID = new HashSet<String>();
		BrowserContentPane currentClosureRootPane;
		Set<BrowserContentPane> parentPath = new HashSet<BrowserContentPane>();
		Set<BrowserContentPane> hAlignedPath = new HashSet<BrowserContentPane>();
		boolean hAlignedPathOnSelection = false;

		Set<Row> tempClosure = new HashSet<Row>();
		public BrowserContentPane tempClosureOrigin;
	}

	final RowsClosure rowsClosure;

	private boolean suppressReload = false;
	static boolean suppressReloadStatic = false;
	
	/**
	 * Alias for row number column.
	 */
	private static final String ROWNUMBERALIAS = "RN";

	protected static final String UNKNOWN = "- unknown column -";

	public static final int MAXBLOBLENGTH = 32;
	public static final int MAXCLOBLENGTH = 4000 - 16;

	private static final KeyStroke KS_COPY_TO_CLIPBOARD = KeyStroke.getKeyStroke(KeyEvent.VK_C, InputEvent.CTRL_DOWN_MASK);
	private static final KeyStroke KS_ECOPY_TO_CLIPBOARD = KeyStroke.getKeyStroke(KeyEvent.VK_C, InputEvent.CTRL_DOWN_MASK | InputEvent.SHIFT_DOWN_MASK);
	private static final KeyStroke KS_SQLCONSOLE = KeyStroke.getKeyStroke(KeyEvent.VK_ENTER, InputEvent.CTRL_DOWN_MASK);
	private static final KeyStroke KS_DESELECT = KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0);
    private static final KeyStroke KS_QUERYBUILDER = KeyStroke.getKeyStroke(KeyEvent.VK_Q, InputEvent.CTRL_DOWN_MASK);
	private static final KeyStroke KS_FILTER = KeyStroke.getKeyStroke(KeyEvent.VK_I, InputEvent.CTRL_DOWN_MASK);
	public static final KeyStroke KS_FIND = KeyStroke.getKeyStroke(KeyEvent.VK_F, InputEvent.CTRL_DOWN_MASK);
	private static final KeyStroke KS_EDIT = KeyStroke.getKeyStroke(KeyEvent.VK_E, InputEvent.CTRL_DOWN_MASK);

	private Action copyAction;
	private Action ecopyAction;

	protected boolean useWhereClauseEditor() {
		return true;
	}

	/**
	 * And-condition-combobox model.
	 */
	private final DefaultComboBoxModel<Object> andCondModel = new DefaultComboBoxModel<Object>();

	private boolean isTableFilterEnabled = false;

	/**
	 * Enables or disables the table content filter.
	 *
	 * @param isTableFilterEnabled {@code true} to enable the filter
	 */
	public void setTableFilterEnabled(boolean isTableFilterEnabled) {
		this.isTableFilterEnabled = isTableFilterEnabled;
	}

	static class SqlStatementTable extends Table {
		public SqlStatementTable(String name, PrimaryKey primaryKey, boolean defaultUpsert) {
			super(name, primaryKey, defaultUpsert, false);
		}
	}

	/**
	 * Constructor.
	 *
	 * @param dataModel
	 *            the data model
	 * @param table
	 *            table to read rows from. Opens SQL browser if table is <code>null</code>.
	 * @param condition
	 *            initial condition
	 * @param session
	 *            DB session
	 * @param parentRows
	 *            all parent rows, if there are more than 1
	 * @param association
	 *            {@link Association} with parent row
	 * @param parentFrame
	 *            the parent frame
	 * @param rowsClosure
	 *            the rows closure
	 * @param selectDistinct
	 *            if {@code true}, use SELECT DISTINCT
	 * @param reload
	 *            if {@code true}, reload rows on creation
	 * @param executionContext
	 *            the execution context
	 */
	@SuppressWarnings({ "rawtypes", "unchecked" })
	public BrowserContentPane(final DataModel dataModel, final Table table, String condition, Session session, List<Row> parentRows,
			final Association association, final Frame parentFrame, RowsClosure rowsClosure,
			Boolean selectDistinct, boolean reload, ExecutionContext executionContext) {
		this.table = table;
		this.session = session;
		this.dataModel = dataModel;
		this.rowIdSupport = new RowIdSupport(dataModel, session.dbms, executionContext);
		this.parentRows = parentRows;
		this.association = association;
		this.rowsClosure = rowsClosure;
		this.executionContext = executionContext;

		rowIdSupport.setUseRowIdsOnlyForTablesWithoutPK(true);

		suppressReload = true;

		if (table == null) {
			this.table = new SqlStatementTable(null, null, false);
		}

		initComponents(); UIUtil.initComponents(this);

		createRowInSubsetLabel();

		initOnSelectionButton();
		onLabel.setIcon(emptyScIcon);
		onLabel.setHorizontalTextPosition(SwingConstants.LEFT);
		on.addMouseListener(new MouseListener() {
			@Override
			public void mouseReleased(MouseEvent e) {
				if (onButton != null) {
					onButton.onMouseReleased(e);
				}
			}
			@Override
			public void mouseExited(MouseEvent e) {
				if (onButton != null) {
					onButton.onMouseExited();
				}
			}
			@Override
			public void mouseEntered(MouseEvent e) {
				if (onButton != null) {
					onButton.onMouseEntered();
				}
			}
			@Override
			public void mousePressed(MouseEvent e) {
				if (onButton != null) {
					onButton.doClick();
				}
			}
			@Override
			public void mouseClicked(MouseEvent e) {
				if (onButton != null) {
					onButton.doClick();
				}
			}
		});
		
		jToolBar1.setFloatable(false);
		jToolBar2.setFloatable(false);
		
		if (UIUtil.plaf.isFlat) {
			removeConditionButton.setBackground(Colors.Color_220_220_255);
		}
		
		if (UIUtil.plaf == PLAF.FLATDARK) {
			statusPanel.setBackground(Colors.Color_BrCoPa_StatusBG);
			sortColumnsPanel.setBackground(statusPanel.getBackground());
			hAlignButtonPanel.setBackground(statusPanel.getBackground());
			findColumnsPanel.setBackground(statusPanel.getBackground());
		}

		cancelLoadButton.setIcon(UIUtil.scaleIcon(cancelLoadButton, cancelIcon));

        conditionEditorButton.setIcon(UIUtil.scaleIcon(this, findColumnIconWhere));
		conditionEditorButton.setText(null);
		loadButton.setIcon(runIcon);
		loadButton.setHorizontalTextPosition(SwingConstants.RIGHT);
		try {
			Icon errorIcon = UIManager.getIcon("OptionPane.errorIcon");
			errorLabel.setIcon(errorIcon);
			errorLabel.setText(null);
		} catch (Throwable t) {
			// ignore
		}

		andCondition.getEditor().getEditorComponent().setFont(UIUtil.getSQLEditorFont());

		loadingCauseLabel.setVisible(false);
		sortColumnsCheckBox.setVisible(false);

		ImageIcon scaledFindColumnIcon1 = UIUtil.scaleIcon(this, findColumnIcon1);
		ImageIcon scaledFindColumnIcon2 = UIUtil.scaleIcon(this, findColumnIcon2);

		findColumnsLabel.setText(getQueryBuilderDialog() != null? null : "Find Column");
		findColumnsLabel.setToolTipText("Find Column...");
		findColumnsLabel.setIcon(scaledFindColumnIcon1);
		findColumnsLabel.setName("no-tt-indicator");
				if (!UIUtil.plaf.isFlat) {
			findColumnsLabel.setBorder(new javax.swing.border.SoftBevelBorder(javax.swing.border.BevelBorder.RAISED));
		}

		findColumnsLabel.addMouseListener(new java.awt.event.MouseAdapter() {
			private boolean in = false;
			private boolean active = false;

			@Override
			public void mousePressed(MouseEvent e) {
				if (findColumnsLabel.isEnabled()) {
					UIUtil.invokeLater(new Runnable() {
						@Override
						public void run() {
							in = false;
							updateBorder();
							if (findColumnsPanel.isShowing()) {
								Point point = new Point(0, findColumnsPanel.getHeight());
								SwingUtilities.convertPointToScreen(point, findColumnsPanel);
								active = true;
								updateBorder();
								findColumns((int) point.getX(), (int) point.getY(), currentRowsTableReference == null? rowsTable : currentRowsTableReference.get(), currentRowsSortedReference == null? sortColumnsCheckBox.isSelected() : currentRowsSortedReference.get(), () -> { active = false; updateBorder(); });
							}
						}
					});
				}
			}

			@Override
			public void mouseEntered(java.awt.event.MouseEvent evt) {
				if (findColumnsLabel.isEnabled()) {
					in = true;
					updateBorder();
				}
			}

			@Override
			public void mouseExited(java.awt.event.MouseEvent evt) {
				in = false;
				updateBorder();
			}

			private void updateBorder() {
				if (UIUtil.plaf.isFlat) {
					findColumnsPanel.setBackground(active? UIUtil.BG_FLATSELECTED : in? UIUtil.BG_FLATMOUSEOVER : null);
				} else {
					findColumnsLabel.setBorder(new javax.swing.border.SoftBevelBorder(in || active? javax.swing.border.BevelBorder.LOWERED : javax.swing.border.BevelBorder.RAISED));
				}
				findColumnsLabel.setIcon(in || active? scaledFindColumnIcon2 : scaledFindColumnIcon1);
			}
		});


		ImageIcon scaledhAlignButtonIcon1 = hAlignButtonIcon1;
		ImageIcon scaledhAlignButtonIcon2 = hAlignButtonIcon2;

		hAlignButtonLabel.setText(getQueryBuilderDialog() != null? null : "Find Column");
		hAlignButtonLabel.setToolTipText("Align horizontally with predecessors");
		hAlignButtonLabel.setIcon(scaledhAlignButtonIcon1);
		if (!UIUtil.plaf.isFlat) {
			hAlignButtonLabel.setBorder(new javax.swing.border.SoftBevelBorder(javax.swing.border.BevelBorder.RAISED));
		}

		hAlignButtonLabel.addMouseListener(new java.awt.event.MouseAdapter() {
			private boolean in = false;
			private boolean active = false;

			@Override
			public void mousePressed(MouseEvent e) {
				if (hAlignButtonLabel.isEnabled()) {
					UIUtil.invokeLater(new Runnable() {
						@Override
						public void run() {
							updateBorder();
							if (hAlignButtonPanel.isShowing()) {
								Point point = new Point(0, hAlignButtonPanel.getHeight());
								SwingUtilities.convertPointToScreen(point, hAlignButtonPanel);
								active = true;
								updateBorder();
								Timer timer = new Timer(600, e ->  { active = false; updateBorder(); });
								timer.setRepeats(false);
								timer.start();
								++UISettings.s14;

								userActions.forEach(action -> {
									if ("Align Horizontally".equals(action.description)) {
										if (action.isApplicable.get()) {
											action.action.run();
										}
									}
								});
							}
						}
					});
				}
			}

			@Override
			public void mouseEntered(java.awt.event.MouseEvent evt) {
				if (hAlignButtonLabel.isEnabled()) {
					in = true;
					updateBorder();
				}
			}

			@Override
			public void mouseExited(java.awt.event.MouseEvent evt) {
				in = false;
				updateBorder();
			}

			private void updateBorder() {
				if (UIUtil.plaf.isFlat) {
					hAlignButtonPanel.setBackground(active? UIUtil.BG_FLATSELECTED : in? UIUtil.BG_FLATMOUSEOVER : null);
				} else {
					hAlignButtonLabel.setBorder(new javax.swing.border.SoftBevelBorder(in || active? javax.swing.border.BevelBorder.LOWERED : javax.swing.border.BevelBorder.RAISED));
				}
				hAlignButtonLabel.setIcon(in || active? scaledhAlignButtonIcon2 : scaledhAlignButtonIcon1);
			}
		});

		andCondition = new JComboBox2();
		andCondition.setEditable(true);
		andCondition.setMaximumRowCount(12);
		GridBagConstraints gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.HORIZONTAL;
        gridBagConstraints.weightx = 1.0;
        jPanel7.add(andCondition, gridBagConstraints);

		initConditionEditor();
		
		setPendingState(false, false);

		sqlLabel1.setIcon(menuIcon);
		sortColumnsLabel.setIcon(sort123Icon);
		sortColumnsLabel.setText(null);
		sortColumnsPanel.setToolTipText("Sort Columns");

		final ListCellRenderer acRenderer = andCondition.getRenderer();
		andCondition.setRenderer(new ListCellRenderer() {
			@Override
			public Component getListCellRendererComponent(JList list, Object value, int index, boolean isSelected,
					boolean cellHasFocus) {
				Component render = acRenderer.getListCellRendererComponent(list, value, index, isSelected, cellHasFocus);
				if (render instanceof JLabel) {
					if (value != null && value.toString().trim().length() > 0) {
						String tooltip = new BasicFormatterImpl().format(value.toString());
						((JLabel) render).setToolTipText(UIUtil.toHTML(tooltip, 200));
					} else {
						((JLabel) render).setToolTipText(null);
					}
				}
				return render;
			}
		});
		if (andCondition.getEditor() != null && (andCondition.getEditor().getEditorComponent() instanceof JTextField)) {
			JTextField f = ((JTextField) andCondition.getEditor().getEditorComponent());
			f.getDocument().addDocumentListener(new DocumentListener() {
				@Override
				public void removeUpdate(DocumentEvent e) {
					updateTooltip();
				}
				@Override
				public void insertUpdate(DocumentEvent e) {
					updateTooltip();
				}
				@Override
				public void changedUpdate(DocumentEvent e) {
					updateTooltip();
				}
				private void updateTooltip() {
					if (andCondition.getEditor() != null && (andCondition.getEditor().getEditorComponent() instanceof JTextField)) {
						JTextField f = ((JTextField) andCondition.getEditor().getEditorComponent());
						String value = f.getText();
						String ttInfo = "<i>Ctrl+Space</i> for code completion.";
						if (value != null && value.toString().trim().length() > 0) {
							String tooltip = new BasicFormatterImpl().format(value.toString());
							andCondition.setToolTipText("<html>" + UIUtil.toHTMLFragment(tooltip, 200) + "<hr>" + ttInfo);
						} else {
							andCondition.setToolTipText("<html>" + ttInfo);
						}
					}
				}
			});
		}

		andCondModel.addElement("");
		andCondition.setModel(andCondModel);

		andCondition.addItemListener(new ItemListener() {
			@Override
			public void itemStateChanged(ItemEvent e) {
				if (!suppessReloadOnAndConditionAction) {
					if (e.getStateChange() == ItemEvent.SELECTED) {
						Object cond = e.getItem();
						if (cond instanceof String) {
							onConditionChange((String) cond);
						}
						historizeAndCondition(cond);
						reloadRows();
					}
				}
				if (andCondition.getEditor() != null && (andCondition.getEditor().getEditorComponent() instanceof JTextField)) {
					JTextField f = ((JTextField) andCondition.getEditor().getEditorComponent());
					f.setCaretPosition(0);
				}
			}
		});

		initialRowHeight = rowsTable.getRowHeight();

		rowsTable = new JTable() {
			private Color color = Colors.Color_0_0_200_60;

			@Override
			public void paint(Graphics graphics) {
				super.paint(graphics);
				if (!(graphics instanceof Graphics2D)) {
					return;
				}

				int maxI = Math.min(rowsTable.getRowCount(), rows.size());
				Rectangle visRect = rowsTable.getVisibleRect();

				RowSorter<? extends TableModel> sorter = getRowSorter();
				if (sorter != null) {
					maxI = sorter.getViewRowCount();
				}

				Graphics2D g2d = (Graphics2D) graphics;
				g2d.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
				g2d.setStroke(new BasicStroke(1));

				int width = (int) (visRect.width * 1.4);
				int x[] = new int[2];
				int y[] = new int[2];

				for (int i = 0; i < maxI; ++i) {
					int mi = sorter == null? i : sorter.convertRowIndexToModel(i);
					if (mi >= rows.size()) {
						continue;
					}
					Row row = rows.get(mi);
					if (BrowserContentPane.this.rowsClosure.tempClosure.contains(row)) {
						int vi = i;
						g2d.setColor(Colors.Color_255_0_0_50);
						Rectangle r = rowsTable.getCellRect(vi, 0, false);
						x[0] = (int) visRect.getMinX();
						y[0] = (int) r.getMinY();
						r = rowsTable.getCellRect(vi, rowsTable.getColumnCount() - 1, false);
						x[1] = (int) visRect.getMinX() + width;
						y[1] = (int) r.getMaxY();
						GradientPaint paint = new GradientPaint(
								x[0], y[0], Colors.Color_255_0_0_60,
								x[0] + width, y[1], Colors.Color_255_0_0_10);
						g2d.setPaint(paint);
						g2d.fillRect(x[0], y[0], x[1] - x[0], y[1] - y[0]);
					}
				}

				// rows which are part of the subset of the run that keeps its collected rows.
				// Only what is on screen is asked for, and only once per row.
				RowOriginContext rowOriginContext = currentRowOriginContext();
				if (rowOriginContext != null && rowsTable.getRowHeight() > 0) {
					int firstVisible = rowsTable.rowAtPoint(new Point(visRect.x, visRect.y + rowsTable.getRowHeight() / 2));
					if (firstVisible < 0) {
						firstVisible = 0;
					}
					int lastVisible = rowsTable.rowAtPoint(new Point(visRect.x, visRect.y + visRect.height - rowsTable.getRowHeight() / 2));
					if (lastVisible < 0) {
						lastVisible = maxI - 1;
					}
					g2d.setPaint(null);
					for (int i = firstVisible; i <= lastVisible && i < maxI; ++i) {
						int mi = sorter == null? i : sorter.convertRowIndexToModel(i);
						if (mi >= rows.size()) {
							continue;
						}
						Row row = rows.get(mi);
						Boolean isMember = rowOriginMembership.getVerdict(row);
						if (isMember == null) {
							requestRowOriginMembership(row);
						} else if (isMember) {
							// the subject rows are the starting points of the collection and are
							// told apart by their colour
							g2d.setColor(rowOriginMembership.isSubject(row)?
									Colors.rowIsSubjectMarkerColor : Colors.rowInSubsetMarkerColor);
							Rectangle r = rowsTable.getCellRect(i, 0, false);
							g2d.fillRect(0, (int) r.getMinY(), ROW_ORIGIN_MARKER_WIDTH, (int) r.getHeight());
						}
					}
				}

				blockNumbersIgnored = false;
				if (!(!useInheritedBlockNumbers && BrowserContentPane.this.association != null && BrowserContentPane.this.association.isInsertDestinationBeforeSource())) {
					g2d.setPaint(null);
					g2d.setStroke(new BasicStroke(1));

					int c = 0;
					int all = 0;
					for (boolean count: new boolean[] { true, false }) {
						int lastPMIndex = -1;
						for (int i = 0; i < maxI; ++i) {
							int mi = sorter == null? i : sorter.convertRowIndexToModel(i);
							if (mi >= rows.size()) {
								continue;
							}
							Row row = rows.get(mi);
							int parentModelIndex = useInheritedBlockNumbers? row.getInheritedParentModelIndex() : row.getParentModelIndex();
							++all;
							if (parentModelIndex != lastPMIndex) {
								lastPMIndex = parentModelIndex;
								if (count) {
									++c;
								} else {
									int vi = i;
									g2d.setColor(color);
									Rectangle r = rowsTable.getCellRect(vi, 0, false);
									x[0] = (int) r.getMinX();
									y[0] = (int) r.getMinY();
									r = rowsTable.getCellRect(vi, rowsTable.getColumnCount() - 1, false);
									x[1] = (int) r.getMaxX();
									y[1] = (int) r.getMinY();
									g2d.drawPolyline(x, y, 2);
								}
							}
						}
						if (count) {
							if (c == all) {
								blockNumbersIgnored = true;
								break;
							}
						}
					}
				}
//				if (BrowserContentPane.this.getQueryBuilderDialog() != null) { // SQL Console
					int left = -1;
					int last = -1;
					List<Pair<Integer, Integer>> intervall = new ArrayList<Pair<Integer,Integer>>();
					if (copyAllColumns()) {
						intervall.add(new Pair<Integer, Integer>(0, rowsTable.getColumnCount() - 1));
					} else {
						for (int si: rowsTable.getSelectedColumns()) {
							if (left < 0) {
								left = si;
							} else if (last < si - 1) {
								intervall.add(new Pair<Integer, Integer>(left, last));
								left = si;
							}
							last = si;
						}
						if (left >= 0) {
							intervall.add(new Pair<Integer, Integer>(left, last));
						}
					}

					int top = -1;
					last = -1;
					List<Pair<Integer, Integer>> rowIntervall = new ArrayList<Pair<Integer,Integer>>();
					for (int si: rowsTable.getSelectedRows()) {
						if (top < 0) {
							top = si;
						} else if (last < si - 1) {
							rowIntervall.add(new Pair<Integer, Integer>(top, last));
							top = si;
						}
						last = si;
					}
					if (top >= 0) {
						rowIntervall.add(new Pair<Integer, Integer>(top, last));
					}
					for (Pair<Integer, Integer> iv: intervall) {
						for (Pair<Integer, Integer> rowIv: rowIntervall) {
							int[] selectedRows = rowsTable.getSelectedRows();
							if (selectedRows.length > 0) {
								x[0] = Integer.MAX_VALUE;
								y[0] = Integer.MAX_VALUE;
								x[1] = Integer.MIN_VALUE;
								y[1] = Integer.MIN_VALUE;
								Rectangle r = rowsTable.getCellRect(rowIv.a, iv.a, false);
								x[0] = Math.min((int) r.getMinX(), x[0]);
								y[0] = Math.min((int) r.getMinY(), y[0]);
								r = rowsTable.getCellRect(rowIv.b, iv.b, false);
								x[1] = Math.max((int) r.getMaxX(), x[1]);
								y[1] = Math.max((int) r.getMaxY(), y[1]);
								x[0] = (int) Math.max(visRect.getMinX(), x[0]) + 1;
								y[0] = (int) Math.max(visRect.getMinY(), y[0]);
								x[1] = (int) Math.min(visRect.getMaxX(), x[1]) - 2;
								y[1] = (int) Math.min(visRect.getMaxY() - 1, y[1]);
								if (x[0] < x[1] && y[0] < y[1]) {
									g2d.setColor(UIUtil.BG_FLATMOUSEOVER);
									BasicStroke stroke = new BasicStroke();
									g2d.setStroke(stroke);
									g2d.drawRoundRect(x[0], y[0], x[1] - x[0], y[1] - y[0], 8, 8);
									g2d.setColor(Colors.Color_0_0_200_100);
									g2d.setStroke(new BasicStroke(stroke.getLineWidth(), stroke.getEndCap(), stroke.getLineJoin(), stroke.getMiterLimit(), new float[] { 11f, 5f }, (float) ((System.currentTimeMillis() / 50.0 * getAnimationFactor()) % 16)));
									g2d.drawRoundRect(x[0], y[0], x[1] - x[0], y[1] - y[0], 8, 8);
								}
							}
						}
//					}
				}
			}
		};

		this.fullTextSearchPanel = new FullTextSearchPanel(rowsTable);
		fullTextSearchContainerPanel.add(fullTextSearchPanel);
		registerAccelerator(KS_EDIT, new AbstractAction() {
			@Override
			public void actionPerformed(ActionEvent e) {
				setEditMode(!isEditMode);
				updateTableModel();
			}
		}, fullTextSearchPanel.getSearchField());

		jLayeredPane2.remove(rowsTableScrollPane);
		rowsTableScrollPane = new JScrollPane() {
			@Override
			public void paint(Graphics graphics) {
				super.paint(graphics);
				if (!(graphics instanceof Graphics2D)) {
					return;
				}
				Graphics2D g2d = (Graphics2D) graphics;
				g2d.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
				g2d.setStroke(new BasicStroke(1));
				int off = 6;
				Point loc = SwingUtilities.convertPoint(rowsTable.getTableHeader(), new Point(0, Math.max(rowsTable.getTableHeader().getHeight() - half.getIconHeight() - off, 0)), this);

				if (getWhereClauseEditorBaseTable() != null && browserContentCellEditor != null && SessionForUI.isWCEditorSupported(BrowserContentPane.this.session)) {
					Shape clip = g2d.getClip();
					g2d.clipRect(0, 0, getViewportBorderBounds().width, getViewportBorderBounds().height);
					for (int i = 0; i < rowsTable.getColumnCount(); ++i) {
						if (getWhereClauseEditorBaseTable() != null) {
							if (columnHeaderColors != null && columnHeaderColors.length > i && columnHeaderColors[i] != null) {
								int vi = rowsTable.convertColumnIndexToView(i);
								JTableHeader header = rowsTable.getTableHeader();
								Rectangle hr = header.getHeaderRect(vi);
								Color c = columnHeaderColors[i];
								Color c1 = new Color(c.getRed(), c.getGreen(), c.getBlue(), c.getAlpha() * 2); // OK
								Color c2 = new Color(c.getRed(), c.getGreen(), c.getBlue(), 0);
								if (c.getAlpha() % 2 == 0) {
									c = c1;
									c1 = c2;
									c2 = c;
								}
								g2d.setPaint(new GradientPaint(0, 0, c1, 1, hr.height, c2));
								g2d.fillRect(hr.x + 1 + loc.x, hr.y + 6, hr.width - 2, hr.height - 6);
							}
							if (browserContentCellEditor.getColumnTypes().length > i && browserContentCellEditor.isEditable(getWhereClauseEditorBaseTable(), i, null)) {
								int vi = rowsTable.convertColumnIndexToView(i);
								if (useWhereClauseEditor() && vi >= 0 && vi != currentSearchButtonColumnIndex) {
									Point location = calcSearchColumnPosition(vi);
									if (filteredColumns != null && filteredColumns.contains(i)) {
										g2d.drawImage(usedReady.getImage(), location.x + loc.x, location.y + loc.y, null, null);
									} else {
										g2d.drawImage(half.getImage(), location.x + loc.x, location.y + loc.y, null, null);
									}
								}
							}
						}
					}
					if (useWhereClauseEditor() && currentSearchButtonColumnIndex >= 0 && currentSearchButtonIcon != null && currentSearchButtonLocation != null) {
						ImageIcon icon = currentSearchButtonIcon;
						if (filteredColumns != null && filteredColumns.contains(rowsTable.convertColumnIndexToView(currentSearchButtonColumnIndex))) {
							if (currentSearchButtonIcon == ready) {
								icon = usedReady;
							} else if (currentSearchButtonIcon == readySelected) {
								icon = usedReadySelected;
							}
						}
						g2d.drawImage(icon.getImage(), currentSearchButtonLocation.x + loc.x, currentSearchButtonLocation.y + loc.y, null, null);
					}
					g2d.clip(clip);
				}
			}
		};
		rowsTableScrollPane.setWheelScrollingEnabled(false);
        rowsTableScrollPane.setViewportView(rowsTable);

		if (UIUtil.plaf == PLAF.FLATDARK) {
			rowsTable.setBackground(Colors.Color_BrCoPa_TABLE_BG);
		}

		gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        jLayeredPane2.add(rowsTableScrollPane, gridBagConstraints);
        initRowsTableSearchButtonSupport();

		InputMap im = rowsTable.getInputMap();
		Object key = "copyClipboard";
		im.put(KS_COPY_TO_CLIPBOARD, key);
		ActionMap am = rowsTable.getActionMap();
		Action a = new AbstractAction() {
			@Override
			public void actionPerformed(ActionEvent e) {
				JTable tab = rowsTable;
				List<Integer> types = new ArrayList<Integer>();
				if (tab == rowsTable) {
					for (int t: browserContentCellEditor.getColumnTypes()) {
						types.add(t);
					}
				}
				ExtendetCopyPanel.openDialog(tab, copyAllColumns(), "?no-name?", types, false, true);
			}
		};
		am.put(key, a);
		copyAction = a;
		key = "ecopyClipboard";
		im.put(KS_ECOPY_TO_CLIPBOARD, key);
		am = rowsTable.getActionMap();
		a = new AbstractAction() {
			@Override
			public void actionPerformed(ActionEvent e) {
				JTable tab = rowsTable;
				List<Integer> types = new ArrayList<Integer>();
				if (tab == rowsTable) {
					for (int t: browserContentCellEditor.getColumnTypes()) {
						types.add(t);
					}
				}
				ExtendetCopyPanel.openDialog(tab, copyAllColumns(), "?no-name?", types, false, false);
			}
		};
		am.put(key, a);
		ecopyAction = a;

		rowsTableScrollPane.addMouseListener(new MouseAdapter() {
			@Override
			public void mouseClicked(MouseEvent e) {
				rowsTable.grabFocus();
			}
		});

		registerAccelerator(KS_SQLCONSOLE, new AbstractAction() {
            @Override
            public void actionPerformed(ActionEvent e) {
                rowsTable.grabFocus();
                UIUtil.invokeLater(8, new Runnable() {
                    @Override
                    public void run() {
                        openQueryBuilder(true);
                    }
                });
            }
        });
		registerAccelerator(KS_DESELECT, new AbstractAction() {
            @Override
            public void actionPerformed(ActionEvent e) {
                rowsTable.grabFocus();
                UIUtil.invokeLater(8, new Runnable() {
                    @Override
                    public void run() {
                        try {
                            isDeselecting = true;
                            if (rowsTable.getRowCount() > 0) {
                                rowsTable.getSelectionModel().setSelectionInterval(0, 0);
                            }
                        	rowsTable.clearSelection();
                        	getTableBrowser().forEach(b -> {
                        		if (b.browserContentPane.singleRowDetailsView instanceof ColumnsTable) {
                        			((ColumnsTable) (b.browserContentPane.singleRowDetailsView)).clear();
                        		}
                        	});
                        } catch (Exception e) {
                            // ignore
                        } finally {
                            isDeselecting = false;
                        }
                    }
                });
            }
        });
        registerAccelerator(KS_QUERYBUILDER, new AbstractAction() {
			@Override
			public void actionPerformed(ActionEvent e) {
				rowsTable.grabFocus();
				UIUtil.invokeLater(new Runnable() {
					@Override
					public void run() {
						openQueryBuilder(false);
					}
				});
			}
		});
		registerAccelerator(KS_FILTER, new AbstractAction() {
			@Override
			public void actionPerformed(ActionEvent e) {
				isTableFilterEnabled = !isTableFilterEnabled;
				updateTableModel();
			}
		});
		registerAccelerator(KS_FIND, new AbstractAction() {
			@Override
			public void actionPerformed(ActionEvent e) {
				fullTextSearchPanel.open();
			}
		});
		registerAccelerator(KS_EDIT, new AbstractAction() {
			@Override
			public void actionPerformed(ActionEvent e) {
				setEditMode(!isEditMode);
				updateTableModel();
			}
		});
		
		rowsTable.setAutoCreateRowSorter(true);
		rowsTable.setAutoResizeMode(javax.swing.JTable.AUTO_RESIZE_OFF);
        rowsTableScrollPane.setViewportView(rowsTable);
		rowsTable.setAutoscrolls(false);

		setAndCondition((condition), true);
		from.setText(table == null? " " : this.dataModel.getDisplayName(table));
		adjustGui();
		rowsTable.setShowGrid(false);
		final TableCellRenderer defaultTableCellRenderer = rowsTable.getDefaultRenderer(String.class);

		rowsTable.setDefaultRenderer(Object.class, new TableCellRenderer() {

			final Color BG1 = UIUtil.TABLE_BACKGROUND_COLOR_1;
			final Color BG2 = UIUtil.TABLE_BACKGROUND_COLOR_2;
			final Color BG1_EM = Colors.Color_255_242_240;
			final Color BG2_EM = Colors.Color_255_236_236;
			final Color BG3 =  UIUtil.TABLE_BACKGROUND_COLOR_1_INCLOSURE;
			final Color BG3_2 = UIUtil.TABLE_BACKGROUND_COLOR_2_INCLOSURE;
			final Color BG4 = BG3;
			final Color BG4_2 = BG3_2;
			final Color BG4_LIGHT = Colors.Color_80_200_255_200;
			final Color FG1 = UIUtil.FG_PK;
			final Color FG2 = UIUtil.FG_FK;
			final Font font = new JLabel().getFont();
			final Font nonbold = font.deriveFont(font.getStyle() & ~Font.BOLD);
			final Font italic = font.deriveFont(nonbold.getStyle() | Font.ITALIC);

			@Override
			public Component getTableCellRendererComponent(JTable table, Object value, boolean isSelected, boolean hasFocus, final int row, final int column) {
				boolean cellSelected = isSelected;
			   	boolean isContentTable = "contentTable".equals(table.getName());

				if (BrowserContentPane.this.getQueryBuilderDialog() != null || // SQL Console
					table.getSelectedColumnCount() <= 1 && table.getSelectedRowCount() <= 1) {

					if (table == rowsTable) {
						cellSelected = false;
					}
				}

				TableColumnModel columnModel = rowsTable.getColumnModel();

				boolean found = !foundColumn.isEmpty() && column < columnModel.getColumnCount() && foundColumn.contains(columnModel.getColumn(column).getModelIndex());
				isSelected = !isContentTable && !found && (currentRowSelection == row || currentRowSelection == -2);
				int bgRow = row;
				if (table != rowsTable && !isContentTable) {
					isSelected = false;
					++bgRow;
					if (table.getSelectedRows().length <= 1 && table.getSelectedColumns().length <= 1) {
						for (int sr: table.getSelectedRows()) {
							if (sr == column) {
								isSelected = true;
								break;
							}
						}
					}
				}

				Component render = defaultTableCellRenderer.getTableCellRendererComponent(rowsTable, value, isSelected, false, row, column);
				final RowSorter<?> rowSorter = rowsTable.getRowSorter();
				if (table == rowsTable) {
					if (rowSorter.getViewRowCount() == 0) {
						return render;
					}
				}
				boolean renderRowAsPK = false;
				if (render instanceof JLabel) {
					render.setName("");
					Row r = null;
					int rowIndex = row;
					((JLabel) render).setIcon(null);
					if (row < rowSorter.getViewRowCount()) {
						rowIndex = rowSorter.convertRowIndexToModel(row);
						if (rowIndex < rows.size()) {
							r = rows.get(rowIndex);
							if (r != null) {
								renderRowAsPK = renderRowAsPK(r);
								Object cellContent = r.values.length > column? r.values[column] : null;
								if (cellContent instanceof UIUtil.IconWithText) {
									((JLabel) render).setIcon(((UIUtil.IconWithText) cellContent).icon);
									((JLabel) render).setText(((UIUtil.IconWithText) cellContent).text);
								}
							}
						}
					}
//					((JLabel) render).setBorder(cellSelected? BorderFactory.createEtchedBorder() : null);
					int convertedColumnIndex = rowsTable.convertColumnIndexToModel(column);
					Table type = getResultSetTypeForColumn(convertedColumnIndex);
					if (isContentTable || (!isSelected && (table == rowsTable || !cellSelected))) {
						if (BrowserContentPane.this.getQueryBuilderDialog() != null && // SQL Console
							!isContentTable && !found &&
							BrowserContentPane.this.rowsClosure.currentClosureRowIDs != null &&
							row < rows.size() &&
							row < rowSorter.getViewRowCount() &&
							rowSorter.convertRowIndexToModel(row) < rows.size() &&
							BrowserContentPane.this.rowsClosure.currentClosureRowIDs.contains(new Pair<BrowserContentPane, String>(BrowserContentPane.this, rows.get(rowSorter.convertRowIndexToModel(row)).nonEmptyRowId))) {
							((JLabel) render).setBackground((bgRow % 2) == 0? BG3 : BG3_2);
							if (BrowserContentPane.this.rowsClosure.currentClosureRootID != null
									&& !BrowserContentPane.this.rowsClosure.currentClosureRootID.isEmpty()
									&& BrowserContentPane.this.rowsClosure.currentClosureRootPane == BrowserContentPane.this) {
								String rid = rows.get(rowSorter.convertRowIndexToModel(row)).nonEmptyRowId;
								if (!rid.isEmpty() && BrowserContentPane.this.rowsClosure.currentClosureRootID.contains(rid)) {
									((JLabel) render).setBackground(currentRowSelection >= 0? BG4_LIGHT : (bgRow % 2 == 0? BG4 : BG4_2));
								}
							}
						} else {
							if (!isContentTable && isEditMode && r != null && (r.rowId != null && !r.rowId.isEmpty()) && browserContentCellEditor.isEditable(type, convertedColumnIndex, r.values[convertedColumnIndex])
									&& isPKComplete(type, r) && !rowIdSupport.getPrimaryKey(type, BrowserContentPane.this.session).getColumns().isEmpty()) {
								((JLabel) render).setBackground((bgRow % 2 == 0) ? BG1_EM : BG2_EM);
								render.setName("final");
							} else {
								((JLabel) render).setBackground((bgRow % 2 == 0) ? BG1 : BG2);
							}
						}
					} else {
						((JLabel) render).setBackground(currentRowSelection == row? BG4 : (bgRow % 2 == 0? BG4 : BG4_2));
					}
					if (table != rowsTable && isEditMode && r != null && (r.rowId != null && !r.rowId.isEmpty()) && browserContentCellEditor.isEditable(type, convertedColumnIndex, r.values[convertedColumnIndex])
								&& isPKComplete(type, r) && !rowIdSupport.getPrimaryKey(type, BrowserContentPane.this.session).getColumns().isEmpty()) {
						((JLabel) render).setBackground((column % 2 == 0) ? BG1_EM : BG2_EM);
						render.setName("final");
					}
					((JLabel) render).setForeground(
							renderRowAsPK || pkColumns.contains(convertedColumnIndex) || (pkColumnsConsole.contains(convertedColumnIndex) /* && !fkColumnsConsole.contains(convertedColumnIndex) */)? FG1 :
								fkColumns.contains(convertedColumnIndex) || fkColumnsConsole.contains(convertedColumnIndex) ? FG2 :
										Colors.Color_0_0_0);
					boolean isNull = false;
					if (((JLabel) render).getText() == UIUtil.NULL || ((JLabel) render).getText() == UNKNOWN) {
						((JLabel) render).setForeground(Colors.Color_153_153_153);
						((JLabel) render).setText(" null  ");
						((JLabel) render).setFont(italic);
						isNull = true;
					}
					if (found) {
						Color background = render.getBackground();
						render.setBackground(
								UIUtil.plaf == PLAF.FLATDARK?
										new Color(
												Math.min((int)(background.getRed() * 1.0 + 0), 255), // OK
												Math.min((int)(background.getGreen() * 1.00 + 43), 255),
												Math.min((int)(background.getBlue() * 1.00 + 0), 255),
												background.getAlpha())
									:
										new Color(
											Math.max((int)(background.getRed()), 0),
											Math.max((int)(background.getGreen() * 0.90), 0),
											Math.max((int)(background.getBlue() * 0.91), 0),
											background.getAlpha()));
						render.setName("found");
					}
					try {
						((JLabel) render).setToolTipText(null);
						if (isNull) {
							((JLabel) render).setFont(
									// highlightedRows.contains(rowSorter.convertRowIndexToModel(row)) ? italicBold :
									italic);
						} else {
							((JLabel) render).setFont(
									// highlightedRows.contains(rowSorter.convertRowIndexToModel(row)) ? bold :
									nonbold);
							String text = ((JLabel) render).getText();
							if (text.length() > 400 || text.indexOf('\n') >= 0 || text.indexOf((char) 182) >= 0) {
								String tip = tipCache.get(text);
								if (tip == null) {
									tip = UIUtil.toHTML(hardWrap(text.replace((char) 182, '\n')), 200);
									tipCache.put(text, tip);
								}
								((JLabel) render).setToolTipText(tip);
							} else if (text.length() > 10) {
								((JLabel) render).setToolTipText(text);
							}
						}
						boolean isNumber = false;
						if (table == rowsTable || isContentTable) {
							synchronized (rowColumnTypes) {
								int ci = table.getColumnModel().getColumn(column).getModelIndex();
								if (rowColumnTypes.size() > ci) {
									switch (rowColumnTypes.get(ci)) {
									case Types.BIGINT:
									case Types.DECIMAL:
									case Types.DOUBLE:
									case Types.FLOAT:
									case Types.INTEGER:
									case Types.NUMERIC:
									case Types.REAL:
									case Types.SMALLINT:
										isNumber = true;
									}
								}
							}
						}
						if (isNumber) {
							((JLabel) render).setHorizontalAlignment(JLabel.RIGHT);
						} else {
							((JLabel) render).setHorizontalAlignment(JLabel.LEFT);
						}
					} catch (Exception e) {
						// ignore
					}
					if (table == rowsTable && r != null && convertedColumnIndex >= 0 && convertedColumnIndex < r.values.length) {
						Object lobCellContent = r.values[convertedColumnIndex];
						if (lobCellContent instanceof BlobLengthPlaceholder) {
							final BlobLengthPlaceholder placeholder = (BlobLengthPlaceholder) lobCellContent;
							// Checked before marking a request: while the primary key is not
							// (yet) known, no scan is started and nothing is marked, so the
							// next render can still start one once it is.
							final boolean reloadable = isLobReloadable(r, convertedColumnIndex);
							if (!measuringColumnWidths && reloadable) {
								// A request that ends without a result is released again (see
								// BlobLengthPlaceholder#releaseRequest/#releaseAfterFailure): on
								// a slow database it may still be queued when the rows are
								// reloaded (cancelled), or fail with a timeout - it must not
								// leave the cell untyped for good.
								if (placeholder.markRequested()) {
									final Row scanRow = r;
									final int scanColumn = convertedColumnIndex;
									final Object scanContext = new Object();
									pendingLobBackgroundScanContexts.add(scanContext);
									retrieveLobContentType(scanRow, scanColumn, scanContext, LOB_BACKGROUND_SCAN_PRIORITY, t -> {
										pendingLobBackgroundScanContexts.remove(scanContext);
										if (t != null) {
											placeholder.setGuessedType(t);
											rowsTable.repaint();
										}
									}, cancelled -> {
										pendingLobBackgroundScanContexts.remove(scanContext);
										if (cancelled) {
											placeholder.releaseRequest();
										} else if (placeholder.releaseAfterFailure()) {
											rowsTable.repaint();
										}
									});
								}
								LobContentType guessedType = placeholder.getGuessedType();
								if (guessedType != null && guessedType.isImage() && placeholder.markThumbnailRequested()) {
									final Row iconRow = r;
									final int iconColumn = convertedColumnIndex;
									final Object iconContext = new Object();
									pendingLobBackgroundScanContexts.add(iconContext);
									retrieveLobImagePreview(iconRow, iconColumn, placeholder, BLOB_BUTTON_ICON_SIZE, BLOB_BUTTON_ICON_SIZE,
											LOB_BACKGROUND_SCAN_PRIORITY, iconContext, img -> {
										pendingLobBackgroundScanContexts.remove(iconContext);
										if (img != null) {
											placeholder.setThumbnailIcon(new ImageIcon(img));
											rowsTable.repaint();
										}
									}, cancelled -> {
										pendingLobBackgroundScanContexts.remove(iconContext);
										if (cancelled) {
											placeholder.releaseThumbnailRequest();
										} else if (placeholder.releaseThumbnailRequestAfterFailure()) {
											rowsTable.repaint();
										}
									});
								}
								if ((guessedType == LobContentType.ZIP || guessedType == LobContentType.GZIP) && placeholder.markSingleEntryTypeRequested()) {
									final Row zipRow = r;
									final int zipColumn = convertedColumnIndex;
									final Object zipContext = new Object();
									pendingLobBackgroundScanContexts.add(zipContext);
									retrieveZipSingleEntryType(zipRow, zipColumn, zipContext, LOB_BACKGROUND_SCAN_PRIORITY, entryType -> {
										pendingLobBackgroundScanContexts.remove(zipContext);
										if (entryType != null) {
											placeholder.setSingleEntryType(entryType);
											rowsTable.repaint();
										}
									}, cancelled -> {
										pendingLobBackgroundScanContexts.remove(zipContext);
										if (cancelled) {
											placeholder.releaseSingleEntryTypeRequest();
										} else if (placeholder.releaseSingleEntryTypeRequestAfterFailure()) {
											rowsTable.repaint();
										}
									});
								}
							}
							if (render instanceof JLabel) {
								render = buildBlobViewCell((JLabel) render, placeholder, reloadable);
							}
						}
					}
				}
				if (render instanceof JLabel) {
					if (cellSelected) {
						if (bgRow % 2 == 0) {
							render.setBackground(UIUtil.TABLE_BG1SELECTED);
						} else {
							render.setBackground(UIUtil.TABLE_BG2SELECTED);
						}
					}
					render = fullTextSearchPanel.markOccurrence((JLabel) render, column, row);
				}
				return render;
			}

			Map<String, String> tipCache = new WeakHashMap<String, String>();
		});
		rowsTable.setRowSelectionAllowed(true);
		rowsTable.setColumnSelectionAllowed(true);
		rowsTable.setCellSelectionEnabled(true);
		rowsTable.setEnabled(true);

		rowsTableScrollPane.getVerticalScrollBar().setUnitIncrement(32);
		singleRowViewScrollPane.getVerticalScrollBar().setUnitIncrement(32);

		rowTableListener = new MouseListener() {
			private JPopupMenu lastMenu;

			@Override
			public void mouseReleased(MouseEvent e) {
			}

			@Override
			public void mousePressed(MouseEvent e) {
				JComponent source = (JComponent) e.getSource();
				List<RowBrowser> tableBrowser = getTableBrowser();
				if (getQueryBuilderDialog() != null) { // !SQL Console
					tableBrowser.forEach(b -> {
	                    if (b.browserContentPane.singleRowDetailsView instanceof ColumnsTable) {
	                    	if (b.browserContentPane.singleRowDetailsView != source) {
	                    		((ColumnsTable) (b.browserContentPane.singleRowDetailsView)).clear();
	                    	}
	                    }
	                });
				}
				int ri;
				if (source == rowsTable) {
					ri = rowsTable.rowAtPoint(e.getPoint());
				} else {
					ri = 0;
				}

				/* if (ri >= 0) */ {
					int i = 0;
					boolean noRow = false;
					if (source == rowsTable) {
						i = ri >= 0? rowsTable.getRowSorter().convertRowIndexToModel(ri) : -1;
					} else if (source == rowsTableScrollPane || source == singleRowViewContainterPanel || source == singleRowDetailsView) {
						ri = 0;
						i = 0;
						if (rows.size() != 1 || getQueryBuilderDialog() == null /* SQL Console */) {
							noRow = true;
							ri = -1;
							i = -1;
						}
					}
					Row row = noRow? null : i < 0 || i >= rows.size()? null : rows.get(i);

					if (getQueryBuilderDialog() == null // SQL Console
							|| ((e.getButton() != MouseEvent.BUTTON1 || e.getClickCount() != 1) && (lastMenu == null || !lastMenu.isVisible()))) {
						currentRowSelection = ri;
						onRedraw();
						int x, y;
						if (source != rowsTable) {
							x = e.getX();
							y = e.getY();
						} else {
							Rectangle r = rowsTable.getCellRect(ri, 0, false);
							x = Math.max(e.getPoint().x, (int) r.getMinX());
							y = (int) r.getMaxY() - 2;
						}
						Point p = SwingUtilities.convertPoint(source, x, y, null);
						if (e.getButton() == MouseEvent.BUTTON1 && e.getClickCount() > 1) {
							if (row != null) {
								openDetails(i, p.x + getOwner().getX(), p.y + getOwner().getY());
							}
						} else if (e.getButton() != MouseEvent.BUTTON1) {
							if (getQueryBuilderDialog() != null && // !SQL Console
								row == null && !(source != rowsTable && source != rowsTableScrollPane)) {
								Point loc = e.getLocationOnScreen();
								JPopupMenu popup = createPopupMenu(null, -1, 0, 0, false, false, false);
								JPopupMenu popup2 = createSqlPopupMenu(0, (int) loc.getX(), (int) loc.getY(), false, BrowserContentPane.this);
								popup.add(new JSeparator());
								for (Component c : popup2.getComponents()) {
									popup.add(c);
								}
								UIUtil.fit(popup);
								UIUtil.showPopup(e.getComponent(), e.getX(), e.getY(), popup);
							} else {
								int fri = ri;
								if (ri >= 0 && ((rowsTable.getSelectedRowCount() == 1 && rowsTable.getSelectedColumnCount() == 1)
										|| (!Arrays.stream(rowsTable.getSelectedRows()).anyMatch(sr -> sr == fri)))) {
									rowsTable.getSelectionModel().clearSelection();
									rowsTable.setRowSelectionInterval(ri, ri);
									rowsTable.setColumnSelectionInterval(0, 0);
								}
								
								Set<Integer> selectedRowsIndexes = new TreeSet<>();
								try {
									for (int si: rowsTable.getSelectedRows()) {
										selectedRowsIndexes.add(rowsTable.getRowSorter().convertRowIndexToModel(si));
									}
								} catch (Exception ex) {
									LogUtil.warn(ex);
								}
								JPopupMenu popup;
								final Row row1 = row;
								final int rowIndex = i;
								popup = createPopupMenu(rowsTable, row1, rowIndex, selectedRowsIndexes, p.x + getOwner().getX(), p.y + getOwner().getY(), rows.size() == 1, null, null, null, true, true, source != rowsTable && source != rowsTableScrollPane);

								if (popup != null) {
									if (row != null && !row.nonEmptyRowId.isEmpty()) {
										for (Row r: rows) {
											if (r.nonEmptyRowId.equals(row.nonEmptyRowId) && BrowserContentPane.this.rowsClosure.currentClosureRootID.contains(r.nonEmptyRowId) && getQueryBuilderDialog() != null) {
												currentRowSelection = -1;
												onRedraw();
												break;
											}
										}
										int cvi = rowsTable.columnAtPoint(e.getPoint());
										if (cvi >= 0 && rows.size() > 1) {
											int ci = rowsTable.convertColumnIndexToModel(cvi);
											Table wcBaseTable = getWhereClauseEditorBaseTable();
											if (wcBaseTable != null && browserContentCellEditor != null && browserContentCellEditor.isEditable(wcBaseTable, ci, row.values[ci], true)) {
												boolean isNull = row.values[ci] == null || row.values[ci] == UIUtil.NULL;
												String valAsString = isNull? "null" : browserContentCellEditor.cellContentToText(ci, row.values[ci]);
												for (int n = 0; n < popup.getComponentCount(); ++n) {
													if ("selectRow".equals(popup.getComponent(n).getName())) {
														String colName = wcBaseTable.getColumns().get(ci).name;
														boolean isNumber = row.values[ci] instanceof Number || row.values[ci] instanceof Boolean;
														String sql = isNull? "null" : isNumber? valAsString : ("'" + (valAsString.replace("'", "''")) + "'");
														if (source == rowsTable && i >= 0) {
															Object v = rowsTable.getModel().getValueAt(i, ci);
															sql = v == null || isNull? "null" : !isNumber? ("'" + (v.toString().replace("'", "''")) + "'") : v.toString();
														}
														String op = isNull? " is " : " = ";
														String tooltip = "<html>Find rows where: <font color=" + Colors.HTMLColor_fg_fk + ">" + colName + "</font>" + op + "<font color=" + Colors.HTMLColor_005500 + ">" + sql + "</font></html>";
														colName = Quoting.staticUnquote(colName.replaceFirst("^[^\\.]*\\.", ""));
														int max = 20;
														if (colName.length() > max + 2) {
															colName = colName.substring(0, max) + "...";
														}
														max = 30;
														if (sql.length() > max + 2) {
															sql = sql.substring(0, max) + "...";
														}
														JMenuItem item = new JMenuItem("<html>Find by: <font color=" + Colors.HTMLColor_fg_fk + ">" + colName + "</font>" + op + "<font color=" + Colors.HTMLColor_005500 + ">" + sql + "</font></html>");
														item.setToolTipText(tooltip);
														item.setIcon(UIUtil.scaleIcon(item, findColumnIcon1));
														item.addActionListener(e2 -> {
															WhereConditionEditorPanel wcep = getWhereConditionEditorPanel(BrowserContentPane.this.getRowBrowser());
															if (wcep != null) {
																Column column = wcBaseTable.getColumns().get(ci);
																if (column != null) {
																	UIUtil.invokeLater(4, () -> {
																		wcep.acceptValue(column, valAsString);
																		onConditionChange(getAndConditionText());
																	});
																}
															}
														});
														popup.add(item, n);
														break;
													}
												}
											}
										}
									}
									
									UIUtil.showPopup(source, x, y, popup);
									popup.addPropertyChangeListener("visible", new PropertyChangeListener() {
										@Override
										public void propertyChange(PropertyChangeEvent evt) {
											if (Boolean.FALSE.equals(evt.getNewValue())) {
												currentRowSelection = -1;
												onRedraw();
											}
										}
									});
								}
								lastMenu = popup;
							}
						} else {
							setCurrentRowSelectionAndReloadChildrenIfLimitIsExceeded(ri, false);
						}
					} else if (e.getComponent() == singleRowViewScrollContentPanel || e.getSource() == singleRowViewContainterPanel
							|| e.getComponent() == singleRowDetailsView || e.getSource() == singleRowDetailsView) {
						if (getQueryBuilderDialog() != null) { // !SQL Console
							for (RowBrowser tb: tableBrowser) {
								try {
									tb.browserContentPane.isUpdatingTableModel = true;
									tb.browserContentPane.rowsTable.clearSelection();
								} finally {
									tb.browserContentPane.isUpdatingTableModel = false;
								}
							}
							setCurrentRowSelectionAndReloadChildrenIfLimitIsExceeded(0, false);
						}
					}
				}
			}

			@Override
			public void mouseExited(MouseEvent e) {
			}

			@Override
			public void mouseEntered(MouseEvent e) {
			}

			@Override
			public void mouseClicked(MouseEvent e) {
			}
		};

		rowsTable.addMouseListener(rowTableListener);
		rowsTableScrollPane.addMouseListener(rowTableListener);
		singleRowViewScrollPane.addMouseListener(rowTableListener);
		singleRowViewContainterPanel.addMouseListener(rowTableListener);

		// Separate, additional listeners for the "View..." affordance on BLOB cells
		// with a resolved, displayable content type (see buildBlobViewCell). Kept
		// separate from rowTableListener (rather than folded into it) to avoid
		// touching its large, intricate existing click/selection/popup handling.
		rowsTable.addMouseListener(new MouseAdapter() {
			@Override
			public void mousePressed(MouseEvent e) {
				// mousePressed, not mouseClicked: mouseClicked is only synthesized
				// when press+release resolve to the same target with no intervening
				// state change, and the first press on an unfocused table also
				// triggers focus transfer / internal-frame activation as a side
				// effect - which can suppress the synthesized click. rowTableListener
				// (below) has the same real-mousePressed / no-op-mouseClicked shape
				// for the same reason.
				if (e.getButton() != MouseEvent.BUTTON1) {
					return;
				}
				if (blobViewCellAt(e.getPoint()) == null) {
					return;
				}
				int viewRow = rowsTable.rowAtPoint(e.getPoint());
				int viewColumn = rowsTable.columnAtPoint(e.getPoint());
				int modelRow = rowsTable.getRowSorter().convertRowIndexToModel(viewRow);
				int modelColumn = rowsTable.convertColumnIndexToModel(viewColumn);
				openLobViewer(rows.get(modelRow), modelColumn, rowsTable);
			}
		});
		rowsTable.addMouseMotionListener(new MouseMotionAdapter() {
			@Override
			public void mouseMoved(MouseEvent e) {
				boolean isBlobViewCell = blobViewCellAt(e.getPoint()) != null;
				rowsTable.setCursor(isBlobViewCell ? Cursor.getPredefinedCursor(Cursor.HAND_CURSOR) : Cursor.getDefaultCursor());
			}
		});

		rowsTable.addMouseListener(tempClosureListener);
		rowsTable.addMouseMotionListener(tempClosureListener);
		rowsTableScrollPane.addMouseListener(tempClosureListener);
		rowsTableScrollPane.addMouseMotionListener(tempClosureListener);
		singleRowViewContainterPanel.addMouseListener(tempClosureListener);
		singleRowViewContainterPanel.addMouseMotionListener(tempClosureListener);

		if (getQueryBuilderDialog() != null) { // !SQL Console
			rowsTable.getSelectionModel().addListSelectionListener(new ListSelectionListener() {
				List<Integer> prevSelectedRows = null;
				Timer timer = null;
				boolean pending = false;
				@Override
				public void valueChanged(ListSelectionEvent e) {
					if (isUpdatingTableModel || isDeselecting) {
						selectRows();
						return;
					}
					if (!pending) {
						pending = true;
						UIUtil.invokeLater(() -> {
							selectRows();
							pending = false;
						});
					}
				}
				private void selectRows() {
					List<Integer> selectedRows = new ArrayList<Integer>();
					if (isUpdatingTableModel) {
						prevSelectedRows = selectedRows;
						return;
					} else {
						for (RowBrowser tb: getTableBrowser()) {
							if (tb.browserContentPane != BrowserContentPane.this) {
								try {
									tb.browserContentPane.isUpdatingTableModel = true;
									tb.browserContentPane.rowsTable.clearSelection();
								} finally {
									tb.browserContentPane.isUpdatingTableModel = false;
								}
							}
						}
					}
					for (int si: rowsTable.getSelectedRows()) {
						selectedRows.add(si);
					}
					if (prevSelectedRows == null || !prevSelectedRows.equals(selectedRows)) {
						Component parent = SwingUtilities.getWindowAncestor(BrowserContentPane.this);
						if (parent == null) {
							parent = BrowserContentPane.this;
						}
						boolean withWaitCursor = selectedRows.size() > 500;
						if (withWaitCursor) {
							UIUtil.setWaitCursor(parent);
						}
						try {
							prevSelectedRows = selectedRows;
							resetCurrentRowSelection();
							for (int si: selectedRows) {
								setCurrentRowSelection(si, true, true, selectedRows.size() == 1);
							}
							setCurrentRowSelection(-1, true);
							startTimer();
						} finally {
							if (withWaitCursor) {
								UIUtil.resetWaitCursor(parent);
							}
						}
					}
				}

				private void startTimer() {
			    	final Timer newTimer = new Timer(100, null);
			    	timer = newTimer;
			    	timer.addActionListener(new ActionListener() {
						@Override
						public void actionPerformed(ActionEvent e) {
							if (newTimer == timer) {
								reloadChildrenIfLimitIsExceeded();
							}
						}
					});
					timer.setRepeats(false);
					timer.start();
				}
			});
		}

		openEditorButton.setIcon(UIUtil.scaleIcon(this, conditionEditorIcon));
		openEditorButton.setText(null);

		final List<Consumer<String>> openConditionEditor = new ArrayList<Consumer<String>>();

		final Runnable createConditionEditor = new Runnable() {
			@Override
			public void run() {
				createConditionEditor();
			}

			public void createConditionEditor() {
				if (andConditionEditor == null) {
					andConditionEditor = new DBConditionEditor(parentFrame, dataModel) {
						@Override
						protected void consume(String cond) {
							if (cond != null) {
								if (!getAndConditionText().equals((cond))) {
									setAndCondition(cond, true);
									onConditionChange(cond);
									loadButton.grabFocus();
									reloadRows();
								}
							}
							openEditorButton.setSelected(false);
						}

						@Override
						protected List<RSyntaxTextArea> getEditorPanesCache() {
							return BrowserContentPane.this.getEditorPanesCache();
						}
					};
					if (andCondition.getEditor().getEditorComponent() instanceof JTextField) {
						andConditionEditor.observe((JTextField) andCondition.getEditor().getEditorComponent(), openConditionEditor.get(0));
					}
				}
			}
		};

		openConditionEditor.add(new Consumer<String>() {
			@Override
			public void accept(String text) {
				openConditionEditor(text);
			}

			public void openConditionEditor(String text) {
				createConditionEditor.run();
				openEditorButton.setSelected(true);
				final Point pos = new Point(andCondition.getX(), andCondition.getY());
				SwingUtilities.convertPointToScreen(pos, andCondition.getParent());
				Window owner = SwingUtilities.getWindowAncestor(BrowserContentPane.this);
				andConditionEditor.setLocationAndFit(pos, owner != null? owner.getX() + owner.getWidth() - 8: Integer.MAX_VALUE);
				Set<Association> neighbors = new HashSet<Association>();
				if (association != null) {
					neighbors.add(association.reversalAssociation);
				}
				List<RowBrowser> children = getChildBrowsers();
				if (children != null) {
					children.forEach(child -> {
						if (child.association != null) {
							neighbors.add(child.association);
						}
					});
				}
				andConditionEditor.edit(text, "Table", "A", table, null, null, null, false, true, neighbors, BrowserContentPane.this.dataModel);
			}
		});

		openEditorButton.addActionListener(new ActionListener() {
			@Override
			public void actionPerformed(ActionEvent e) {
				UIUtil.invokeLater(new Runnable() {
					@Override
					public void run() {
						createConditionEditor.run();
						openConditionEditor.get(0).accept(getAndConditionText());
					}
				});
			}
		});
		if (andCondition.getEditor().getEditorComponent() instanceof JTextField) {
			DBConditionEditor.initialObserve((JTextField) andCondition.getEditor().getEditorComponent(), (text) -> {
				createConditionEditor.run();
				andConditionEditor.doCompletion((JTextField) andCondition.getEditor().getEditorComponent(), openConditionEditor.get(0), false);
			}, () -> {
				createConditionEditor.run();
				andConditionEditor.doCompletion((JTextField) andCondition.getEditor().getEditorComponent(), openConditionEditor.get(0), true);
			});
		}
		relatedRowsLabel.setIcon(blueIcon);
		final Font derivedFont = relatedRowsLabel.getFont().deriveFont(relatedRowsLabel.getFont().getSize() * 1.1f);
		relatedRowsLabel.setFont(derivedFont);
		sqlLabel1.setFont(derivedFont);
		loadButton.setFont(derivedFont);
		relatedRowsPanel.setToolTipText("Navigate to a neighbor table.");
		UIUtil.initToolTip(relatedRowsPanel, relatedRowsLabel);
        Color rRowsBGColor = relatedRowsPanel.getBackground();
		if (UIUtil.plaf.isFlat) {
			relatedRowsPanel.setBorder(null);
		}
		if (!Arrays.stream(createPopupMenu(null, -1, 0, 0, false, false, false).getComponents()).anyMatch(c -> c.isEnabled())) {
			relatedRowsLabel.setEnabled(false);
		} else {
			relatedRowsPanel.addMouseListener(new java.awt.event.MouseAdapter() {
				private JPopupMenu popup;
				private boolean in = false;

				@Override
				public void mousePressed(MouseEvent e) {
					if (e.getButton() == MouseEvent.BUTTON1) {
						loadButton.grabFocus();
						UIUtil.invokeLater(new Runnable() {
							@Override
							public void run() {
								popup = createPopupMenu(null, -1, 0, 0, false, false, false);
								setCurrentRowSelectionAndReloadChildrenIfLimitIsExceeded(-2, false);
								popup.addPropertyChangeListener("visible", new PropertyChangeListener() {
									@Override
									public void propertyChange(PropertyChangeEvent evt) {
										if (Boolean.FALSE.equals(evt.getNewValue())) {
											popup = null;
											updateBorder();
											setCurrentRowSelectionAndReloadChildrenIfLimitIsExceeded(-1, false);
										}
									}
								});
								UIUtil.showPopup(relatedRowsPanel, 0, relatedRowsPanel.getHeight(), popup);
								updateBorder();
							}
						});
					}
				}

				@Override
				public void mouseEntered(java.awt.event.MouseEvent evt) {
					in = true;
					updateBorder();
				}

				@Override
				public void mouseExited(java.awt.event.MouseEvent evt) {
					in = false;
					updateBorder();
				}

				private void updateBorder() {
					if (UIUtil.plaf.isFlat) {
						Color bg = popup != null? UIUtil.BG_FLATSELECTED : in? UIUtil.BG_FLATMOUSEOVER : rRowsBGColor;
						relatedRowsPanel.setBackground(bg);
						relatedRowsLabel.setBackground(bg);
						// relatedRowsPanel.setBorder(BorderFactory.createLineBorder(bg, 1, true));
					} else {
						relatedRowsPanel.setBorder(new javax.swing.border.SoftBevelBorder((in || popup != null) ? javax.swing.border.BevelBorder.LOWERED
							: javax.swing.border.BevelBorder.RAISED));
					}
				}
			});
		}
		sqlPanel.setToolTipText("Open Menu");
		Color sqlPBGColor = sqlPanel.getBackground();
		if (UIUtil.plaf.isFlat) {
			sqlPanel.setBorder(null);
		}
		sqlPanel.addMouseListener(new java.awt.event.MouseAdapter() {
			private JPopupMenu popup;
			private boolean in = false;

			@Override
			public void mousePressed(MouseEvent e) {
				if (e.getButton() == MouseEvent.BUTTON1) {
					loadButton.grabFocus();
					UIUtil.invokeLater(new Runnable() {
						@Override
						public void run() {
							Point loc = sqlPanel.getLocationOnScreen();
							popup = createSqlPopupMenu(0, (int) loc.getX(), (int) loc.getY(), false, BrowserContentPane.this);
							setCurrentRowSelectionAndReloadChildrenIfLimitIsExceeded(-2, false);
							popup.addPropertyChangeListener("visible", new PropertyChangeListener() {
								@Override
								public void propertyChange(PropertyChangeEvent evt) {
									if (Boolean.FALSE.equals(evt.getNewValue())) {
										popup = null;
										updateBorder();
										setCurrentRowSelectionAndReloadChildrenIfLimitIsExceeded(-1, false);
									}
								}
							});
							UIUtil.showPopup(sqlPanel, 0, sqlPanel.getHeight(), popup);
							updateBorder();
						}
					});
				}
			}

			@Override
			public void mouseEntered(java.awt.event.MouseEvent evt) {
				in = true;
				updateBorder();
			}

			@Override
			public void mouseExited(java.awt.event.MouseEvent evt) {
				in = false;
				updateBorder();
			}

			private void updateBorder() {
				if (UIUtil.plaf.isFlat) {
					Color bg = popup != null? UIUtil.BG_FLATSELECTED : in? UIUtil.BG_FLATMOUSEOVER : sqlPBGColor;
					sqlPanel.setBackground(bg);
					sqlLabel1.setBackground(bg);
					// sqlPanel.setBorder(BorderFactory.createLineBorder(bg, 1, true));
				} else {
					sqlPanel.setBorder(new javax.swing.border.SoftBevelBorder((in || popup != null) ? javax.swing.border.BevelBorder.LOWERED
						: javax.swing.border.BevelBorder.RAISED));
				}
			}
		});
		if (selectDistinct != null) {
			selectDistinctCheckBox.setSelected(selectDistinct);
		}
		if (UIUtil.plaf.isFlat) {
			sortColumnsPanel.setBorder(null);
		}
		sortColumnsPanel.addMouseListener(new java.awt.event.MouseAdapter() {
			private JPopupMenu popup;
			private boolean in = false;

			@Override
			public void mousePressed(MouseEvent e) {
				loadButton.grabFocus();
				UIUtil.invokeLater(new Runnable() {
					@Override
					public void run() {
						popup = new JPopupMenu();
						JCheckBoxMenuItem natural = new JCheckBoxMenuItem("Natural column order ");
						natural.setIcon(sort123Icon);
						natural.setSelected(!sortColumnsCheckBox.isSelected());
						natural.addActionListener(new ActionListener() {
							@Override
							public void actionPerformed(ActionEvent e) {
								sortColumnsCheckBox.setSelected(false);
								sortColumnsCheckBoxActionPerformed(null);
								sortColumnsLabel.setIcon(sort123Icon);
							}
						});
						popup.add(natural);
						JCheckBoxMenuItem sorted = new JCheckBoxMenuItem("Alphabetical column order ");
						sorted.setIcon(sortABCIcon);
						sorted.setSelected(sortColumnsCheckBox.isSelected());
						sorted.addActionListener(new ActionListener() {
							@Override
							public void actionPerformed(ActionEvent e) {
								sortColumnsCheckBox.setSelected(true);
								sortColumnsCheckBoxActionPerformed(null);
								sortColumnsLabel.setIcon(sortABCIcon);
							}
						});
						popup.add(sorted);
						popup.add(new JSeparator());
						JMenuItem changeOrder = new JMenuItem("Change natural column order ");
						changeOrder.addActionListener(new ActionListener() {
							@Override
							public void actionPerformed(ActionEvent e) {
								sortColumnsCheckBox.setSelected(false);
								sortColumnsCheckBoxActionPerformed(null);
								sortColumnsLabel.setIcon(sort123Icon);
								UIUtil.invokeLater(new Runnable() {
									@Override
									public void run() {
										changeColumnOrder(table);
									}
								});
							}
						});
						popup.add(changeOrder);
						updateBorder();
						popup.addPropertyChangeListener("visible", new PropertyChangeListener() {
							@Override
							public void propertyChange(PropertyChangeEvent evt) {
								if (Boolean.FALSE.equals(evt.getNewValue())) {
									popup = null;
									updateBorder();
								}
							}
						});
						UIUtil.showPopup(sortColumnsPanel, 0, sortColumnsPanel.getHeight(), popup);
					}
				});
			}

			@Override
			public void mouseEntered(java.awt.event.MouseEvent evt) {
				in = true;
				updateBorder();
			}

			@Override
			public void mouseExited(java.awt.event.MouseEvent evt) {
				in = false;
				updateBorder();
			}

			private void updateBorder() {
				if (UIUtil.plaf.isFlat) {
					sortColumnsPanel.setBackground(popup != null? UIUtil.BG_FLATSELECTED : in? UIUtil.BG_FLATMOUSEOVER : null);
				} else {
					sortColumnsPanel.setBorder(new javax.swing.border.SoftBevelBorder((in || popup != null) ? javax.swing.border.BevelBorder.LOWERED
						: javax.swing.border.BevelBorder.RAISED));
				}
			}
		});

		if (getQueryBuilderDialog() != null) { // SQL Console
			MouseListener showPopupMenu = new MouseAdapter() {
				@Override
				public void mouseClicked(MouseEvent e) {
					if (SwingUtilities.isRightMouseButton(e)) {
						Point loc = e.getLocationOnScreen();
						JPopupMenu popup = createPopupMenu(null, -1, 0, 0, false, false, false);
						JPopupMenu popup2 = createSqlPopupMenu(0, (int) loc.getX(), (int) loc.getY(), false, BrowserContentPane.this);
						popup.add(new JSeparator());
						for (Component c : popup2.getComponents()) {
							popup.add(c);
						}
						UIUtil.fit(popup);
						UIUtil.showPopup(e.getComponent(), e.getX(), e.getY(), popup);
					}
				}
			};
			menuPanel.addMouseListener(showPopupMenu);
			andCondition.addMouseListener(showPopupMenu);
			andCondition.getEditor().getEditorComponent().addMouseListener(showPopupMenu);
			conditionEditorButton.addMouseListener(showPopupMenu);
			sqlPanel.addMouseListener(showPopupMenu);
			relatedRowsPanel.addMouseListener(showPopupMenu);
			deselectButton.addMouseListener(showPopupMenu);

			Stack<JComponent> panels = new Stack<JComponent>();
			panels.add(fullTextSearchContainerPanel);
			while (!panels.isEmpty()) {
				JComponent panel = panels.pop();
				synchronized (panel.getTreeLock()) {
					for (Component comp: panel.getComponents()) {
						if (comp instanceof JComponent) {
							panels.push((JComponent) comp);
							comp.addMouseListener(showPopupMenu);
						}
					}
				}
			}

			panels = new Stack<JComponent>();
			panels.add(menuPanel);
			while (!panels.isEmpty()) {
				JComponent panel = panels.pop();
				synchronized (panel.getTreeLock()) {
					for (Component comp: panel.getComponents()) {
						if (comp instanceof JPanel) {
							if (comp != sqlPanel) {
								if (comp != relatedRowsPanel) {
									panels.push((JPanel) comp);
								}
							}
						} else if (comp instanceof JLabel) {
							comp.addMouseListener(showPopupMenu);
						}
					}
				}
			}

			addMouseListener(showPopupMenu);
			JScrollBar scrollBar = rowsTableScrollPane.getHorizontalScrollBar();
			if (scrollBar != null) {
				scrollBar.addMouseListener(showPopupMenu);
			}
			scrollBar = rowsTableScrollPane.getVerticalScrollBar();
			if (scrollBar != null) {
				scrollBar.addMouseListener(showPopupMenu);
			}
			loadButton.addMouseListener(showPopupMenu);
			if (thumbnail != null) {
				thumbnail.addMouseListener(showPopupMenu);
			}
			UIUtil.invokeLater(() -> {
				if (getRowBrowser() != null && getRowBrowser().internalFrame != null) {
					Object bi = getRowBrowser().internalFrame.getUI();
					if (bi instanceof BasicInternalFrameUI) {
						JComponent northPane = ((BasicInternalFrameUI) bi).getNorthPane();
						if (northPane != null) {
							northPane.addMouseListener(showPopupMenu);
						}
					}
				}
			});
		}

		updateTableModel(0, false, false);

		suppressReload = false;
		if (reload) {
			reloadRows();
		}
	}

	private void initConditionEditor() {
		UIUtil.setLeadingComponent(andCondition, conditionEditorButton);
		conditionEditorButton.setFocusable(false);
		if (UIUtil.plaf.isFlat && andCondition.getEditor() != null && (andCondition.getEditor().getEditorComponent() instanceof JTextField)) {
			JTextField f = ((JTextField) andCondition.getEditor().getEditorComponent());
			JButton clearButton = new JButton();
			clearButton.setText(null);
			clearButton.setIcon(clearIcon);
			UIUtil.setTrailingComponent(f, clearButton);
			clearButton.setEnabled(!f.getText().isEmpty());
			clearButton.addActionListener(e -> {
				setAndCondition("", true);
				reloadRows();
				onConditionChange(getAndConditionText());
			});
			clearButton.setToolTipText("Clear Condition");
			f.getDocument().addDocumentListener(new DocumentListener() {
				@Override
				public void removeUpdate(DocumentEvent e) {
					update();
				}
				@Override
				public void insertUpdate(DocumentEvent e) {
					update();
				}
				@Override
				public void changedUpdate(DocumentEvent e) {
					update();
				}
				private void update() {
					clearButton.setEnabled(!f.getText().isEmpty());
				}
			});
		}
	}

	/**
	 * Returns whether all columns should be copied (i.e., exactly one cell is selected).
	 *
	 * @return {@code true} if all columns should be copied
	 */
	public boolean copyAllColumns() {
		if (rowsTable.getSelectedColumnCount() ==1 && rowsTable.getSelectedRowCount() == 1) {
			return true;
		}
		return false;
	}

	/**
	 * Enables or disables the horizontal align button.
	 *
	 * @param enabled {@code true} to enable the button
	 */
	public void setHAlignButtonEnabled(boolean enabled) {
		hAlignButtonLabel.setEnabled(enabled);
	}

	private int currentSearchButtonColumnIndex = -1;
	private Point currentSearchButtonLocation = null;
	private ImageIcon currentSearchButtonIcon = null;
	private final double F = 1.0;
	private ImageIcon half = UIUtil.scaleIcon(BrowserContentPane.this, findColumnIconWhereHalf, F);
	private ImageIcon ready = UIUtil.scaleIcon(BrowserContentPane.this, findColumnIconWhereReady, F);
	private ImageIcon readySelected = UIUtil.scaleIcon(BrowserContentPane.this, findColumnIconWhereReadySelected, F);
	private ImageIcon usedReady = UIUtil.scaleIcon(BrowserContentPane.this, findColumnIconWhereUsedReady, F);
	private ImageIcon usedReadySelected = UIUtil.scaleIcon(BrowserContentPane.this, findColumnIconWhereUsedReadySelected, F);

	private void initRowsTableSearchButtonSupport() {
		MouseAdapter l = new MouseAdapter() {
			@Override
			public void mouseExited(MouseEvent e) {
				currentSearchButtonColumnIndex = -1;
				jLayeredPane2.repaint();
			}

			@Override
			public void mouseMoved(MouseEvent e) {
				JTableHeader header = (JTableHeader) e.getSource();
				if (!header.isEnabled()) {
		            return;
		        }
		        int column = columnIndex(e, header);
		        if (column >= 0) {
		        	int modelIndex = column;
		        	column = header.getTable().convertColumnIndexToView(column);
		        	if (column < 0) {
		        		header.setToolTipText(null);
		        		return;
		        	}
		        	TableColumn theColumn = header.getColumnModel().getColumn(column);
		        	String nullContraint = null;
		        	int i = theColumn.getModelIndex();
	        		Table tab = getResultSetTypeForColumn(i);
		        	if (tab != null && tab.getName() != null) {
		        		if (i >= 0 && i < tab.getColumns().size()) {
		        			Column col = tab.getColumns().get(i);
		        			if (col != null && col.name != null) {
								nullContraint = col.isNullable? "nullable" : "not null";
								if (BrowserContentPane.this.getQueryBuilderDialog() != null) { // SQL Console
									nullContraint = "</i>" + col.toSQL(null).substring(col.name.length()).trim() + "<i> " + nullContraint;
								}
								if (tab.getName() != null && tab.getName().toUpperCase().equals(tab.getName())) {
			        				nullContraint = nullContraint.toUpperCase();
			        			}
		        			}
		        		}
		        	}
		        	if (alternativeColumnLabelsFull != null && alternativeColumnLabelsFull.length > theColumn.getModelIndex()) {
			        	header.setToolTipText(alternativeColumnLabelsFull[theColumn.getModelIndex()]);
		        	} else {
		        		header.setToolTipText(theColumn.getHeaderValue() == null? "" : (theColumn.getHeaderValue().toString()));
		        	}
		        	if (nullContraint != null && header.getToolTipText() != null && !header.getToolTipText().isEmpty()) {
		        		String ttt = header.getToolTipText();
		        		if (ttt.startsWith("<html")) {
		        			ttt = ttt.replace("</html>",  "<font color=" + Colors.HTMLColor_808080 + "> <i>" + nullContraint + "</i></font></html>");
		        			header.setToolTipText(ttt);
		        		} else {
		        			ttt = "<html>" + UIUtil.toHTMLFragment(ttt, 0) + "<hr>" + "<font color=" + Colors.HTMLColor_808080 + "> <i>" + nullContraint + "</i></font></html>";
		        			header.setToolTipText(ttt);
		        		}
		        	}
		        	currentSearchButtonColumnIndex = column;
		        	if (getWhereClauseEditorBaseTable() != null && browserContentCellEditor.getColumnTypes().length > modelIndex && browserContentCellEditor.isEditable(getWhereClauseEditorBaseTable(), modelIndex, null)) {
			    		currentSearchButtonLocation = calcSearchColumnPosition(column);
						int iconWidth = ready != null? ready.getIconWidth() : 0;
						int dx = currentSearchButtonLocation.x + iconWidth / 2 - e.getX();
						double d = 2 * Math.abs(dx);
						currentSearchButtonIcon = d <= iconWidth * 3.0? readySelected : ready;
		        	} else {
		        		currentSearchButtonColumnIndex = -1;
		        	}
		        } else {
		        	currentSearchButtonColumnIndex = -1;
		        }
		        jLayeredPane2.repaint();
			}

			private long clickedTime = 0;

			public void mouseClicked(MouseEvent e) {
				long t = System.currentTimeMillis();

				if (t - clickedTime < 300) {
					return;
				}

				clickedTime = t;

				JTableHeader header = (JTableHeader) e.getSource();
				if (!header.isEnabled()) {
		            return;
		        }
				JTable tableView = header.getTable();
				TableColumnModel columnModel = tableView.getColumnModel();
				int viewIndex = columnModel.getColumnIndexAtX(e.getX());
				if (!header.isEnabled()) {
		            return;
		        }
		        int column = columnIndex(e, header);
		        Point location = new Point(0, 0);
		        if (column >= 0) {
			        int x = 0;
			        for(int c = 0; c < viewIndex; c++) {
			            x = x + columnModel.getColumn(c).getWidth();
			        }
					location = new Point(x, header.getHeight());
					SwingUtilities.convertPointToScreen(location, header);
		        }
				Point finalLocation = location;
		        if (column >= 0 && SwingUtilities.isRightMouseButton(e) && useWhereClauseEditor()) {
					JPopupMenu menu = new JPopupMenu();
					JMenuItem mi = new JMenuItem("Edit Condition");
					mi.setEnabled(getWhereClauseEditorBaseTable() != null && browserContentCellEditor.getColumnTypes().length > column && browserContentCellEditor.isEditable(getWhereClauseEditorBaseTable(), column, null));
					mi.addActionListener(evt -> {
						openConditionEditor(finalLocation, column, null);
					});
					menu.add(mi);
					Point p = SwingUtilities.convertPoint(e.getComponent(), e.getX(), e.getY(), rowsTable);
					if (e.getComponent() == null) {
						p = new Point(e.getX(), e.getY());
					}
					UIUtil.showPopup(rowsTable, (int) p.getX(), (int) p.getY(), menu);
				} else if (viewIndex >= 0 && viewIndex == currentSearchButtonColumnIndex && currentSearchButtonIcon == readySelected && useWhereClauseEditor()) {
					openConditionEditor(finalLocation, column, null);
				} else if (SwingUtilities.isLeftMouseButton(e)) {
		            JTable table = header.getTable();
		            RowSorter sorter;
		            if (table != null && (sorter = table.getRowSorter()) != null) {
		                int columnIndex = header.columnAtPoint(e.getPoint());
		                if (columnIndex != -1) {
		                    columnIndex = table.convertColumnIndexToModel(
		                            columnIndex);
		                    if (sorter instanceof RowTableRowSorter) {
		                    	((RowTableRowSorter) sorter).doToggleSortOrder(columnIndex);
		                    }
		                }
		            }
		        }
				mouseMoved(e);
				jLayeredPane2.repaint();
			}

			private int columnIndex(MouseEvent e, JTableHeader header) {
				JTable tableView = header.getTable();
				TableColumnModel columnModel = tableView.getColumnModel();
				int viewColumn = columnModel.getColumnIndexAtX(e.getX());
				int column = tableView.convertColumnIndexToModel(viewColumn);
				return column;
			}

			private long pressedTime = 0;

			@Override
			public void mousePressed(MouseEvent e) {
				pressedTime = System.currentTimeMillis();
				mouseMoved(e);
			}

			@Override
			public void mouseReleased(MouseEvent e) {
				long t = System.currentTimeMillis();
				mouseMoved(e);
				if (t - pressedTime < 200) {
					mouseClicked(e);
				}
			}

			@Override
			public void mouseEntered(MouseEvent e) {
				mouseMoved(e);
			}

			@Override
			public void mouseDragged(MouseEvent e) {
				currentSearchButtonColumnIndex = -1;
				jLayeredPane2.repaint();
			}
		};
		rowsTable.getTableHeader().addMouseListener(l);
		rowsTable.getTableHeader().addMouseMotionListener(l);
		try {
			((DefaultTableCellRenderer) rowsTable.getTableHeader().getDefaultRenderer()).setHorizontalAlignment(JLabel.LEFT);
		} catch (Exception e) {
			// ignore
		}
	}

	protected List<RSyntaxTextArea> getEditorPanesCache() {
		return null;
	};

	public static String hardWrap(String text) {
		final int MAXLENTH = 400;
		if (text != null && text.length() > MAXLENTH) {
			if (text.length() > MAXLENTH * 5) {
				text = text.substring(0, MAXLENTH * 4 - 26) + "..." + text.substring(text.length() - 26);
			}
			StringBuilder sb = new StringBuilder();
			int r = 0;
			for (int i = 0; i < text.length(); ++i) {
				char charAt = text.charAt(i);
				sb.append(charAt);
				if ('\n' == charAt) {
					r = 0;
				} else {
					++r;
				}
				if (r > MAXLENTH) {
					sb.append("\n");
					r = 0;
				}
			}
			text = sb.toString();
		}
		return text;
	}

	private void registerAccelerator(KeyStroke ks, AbstractAction a) {
		registerAccelerator(ks, a, this);
		registerAccelerator(ks, a, rowsTable);
		registerAccelerator(ks, a, loadButton);
		registerAccelerator(ks, a, sqlLabel1);
		registerAccelerator(ks, a, relatedRowsLabel);
		registerAccelerator(ks, a, andCondition);
		Component editor = andCondition.getEditor().getEditorComponent();
		if (editor instanceof JComponent) {
			registerAccelerator(ks, a, (JComponent) editor);
		}
	}

	private void registerAccelerator(KeyStroke ks, AbstractAction a, JComponent comp) {
		InputMap im = comp.getInputMap();
		im.put(ks, a);
		ActionMap am = comp.getActionMap();
		am.put(a, a);
	}

	protected abstract boolean renderRowAsPK(Row theRow);

	boolean isPending = false;

	void setPendingState(boolean pending, boolean propagate) {
		isPending = pending;
		((CardLayout) pendingNonpendingPanel.getLayout()).show(pendingNonpendingPanel, "nonpending");
		if (pending) {
			updateMode("pending", null);
		}
		if (propagate) {
			for (RowBrowser child: getChildBrowsers()) {
				child.browserContentPane.setPendingState(pending, propagate);
			}
		}
	}

	protected void historizeAndCondition(Object item) {
		if (item == null || (item.toString().trim().isEmpty() && !item.toString().isEmpty())) {
			return;
		}
		String cond = item.toString().trim();
		if ((cond.isEmpty() && !item.toString().isEmpty())) {
			return;
		}
		for (int i = 0; i < andCondModel.getSize(); ++i) {
			if (item.equals(andCondModel.getElementAt(i))) {
				return;
			}
		}
		andCondModel.insertElementAt(item, 1);
	}

	public boolean suppessReloadOnAndConditionAction = false;

	void setAndCondition(String cond, boolean historize) {
		try {
			suppessReloadOnAndConditionAction = true;
			andCondition.setSelectedItem(cond);
			if (historize) {
				historizeAndCondition(cond);
			}
		} finally {
			suppessReloadOnAndConditionAction = false;
		}
	}

	String getAndConditionText() {
		if (andCondition.getEditor() != null && (andCondition.getEditor().getEditorComponent() instanceof JTextField)) {
			JTextField f = ((JTextField) andCondition.getEditor().getEditorComponent());
			return f.getText();
		}
		Object sel = andCondition.getSelectedItem();
		if (sel == null) {
			return "";
		}
		return sel.toString().trim();
	}

	protected void adjustGui() {
		if (this.association == null) {
			join.setText(" ");
			on.setText(" ");

			jLabel1.setText(" ");
			onLabel.setText(" ");

			jLabel12.setVisible(false);
			java.awt.GridBagConstraints gridBagConstraints = new java.awt.GridBagConstraints();
			gridBagConstraints.gridx = 8;
			gridBagConstraints.gridy = 4;
			gridBagConstraints.gridheight = 1;
			gridBagConstraints.anchor = java.awt.GridBagConstraints.NORTHEAST;
		} else {
			join.setText(this.dataModel.getDisplayName(this.association.source));
			on.setText(!this.association.reversed ? SqlUtil.reversRestrictionCondition(this.association.getUnrestrictedJoinCondition()) : this.association
					.getUnrestrictedJoinCondition());
			join.setToolTipText(join.getText());
			on.setToolTipText(assocToolTip(on.getText(), this.association));
		}
		on.setPreferredSize(new Dimension(1,on.getPreferredSize().height));
	}

	private static String assocToolTip(String condition, Association assoc) {
		return "<html>" + UIUtil.toHTMLFragment(condition, 0) + "<br><hr>FK:&nbsp;<i><font color=" + Colors.HTMLColor_0000dd + ">"
				+ UIUtil.toHTML(assoc.reversed? assoc.reversalAssociation.getName() : assoc.getName(), 0) + "</font></i></html>";
	}

	private class AllNonEmptyItem extends JMenuItem {
		int todo;
		int done;
		private List<ActionListener> todoList = new ArrayList<ActionListener>();
		private List<String> todoNames = new ArrayList<String>();
		/** Row counts as shown in the menu (e.g. ">1000"), parallel to {@link #todoNames}. */
		private List<String> todoCounts = new ArrayList<String>();
		private final String initText = "Counting rows... ";
		private final String baseToolTip = "Open a table browser for every non-empty association group at once.";
		private final int MAX_TOOLTIP_ENTRIES = 12;
		/** Number of table browsers opened without letting the user choose. */
		private final int MAX_COUNT = 12;

		AllNonEmptyItem() {
			setEnabled(false);
			setIcon(allDotIcon);
			setToolTipText(baseToolTip);
			addActionListener(new ActionListener() {
				@Override
				public void actionPerformed(ActionEvent e) {
					if (StepwiseBrowserOpener.isRunning()) {
						return; // still opening the browsers of a previous click
					}
					Component parent = SwingUtilities.getWindowAncestor(BrowserContentPane.this);
					if (parent == null) {
						parent = BrowserContentPane.this;
					}
					if (todoList.size() <= MAX_COUNT) {
						open(todoList, todoNames, parent, e);
						return;
					}
					List<Integer> chosen = OpenRelatedTablesDialog.choose(parent, todoNames, todoCounts, MAX_COUNT);
					if (chosen == null || chosen.isEmpty()) {
						return;
					}
					List<ActionListener> actions = new ArrayList<ActionListener>();
					List<String> names = new ArrayList<String>();
					for (int i: chosen) {
						actions.add(todoList.get(i));
						names.add(todoNames.get(i));
					}
					open(actions, names, parent, e);
				}
			});
		}

		/**
		 * Opens a table browser for each action, arranging the layout once at the end.
		 * Several browsers are opened one per event, so that the user interface stays operable
		 * and the user can cancel (see {@link StepwiseBrowserOpener}).
		 */
		private void open(List<ActionListener> actions, List<String> names, Component parent, ActionEvent e) {
			if (actions.size() == 1) {
				UIUtil.setWaitCursor(parent);
				try {
					Desktop.resetLastArrangeLayoutOnNewTableBrowser();
					actions.get(0).actionPerformed(e);
				} finally {
					UIUtil.resetWaitCursor(parent);
				}
				return;
			}
			final List<ActionListener> theActions = new ArrayList<ActionListener>(actions);
			// one entry for Back/Forward, although the browsers are opened over many events
			// (and also if the user cancels: Back then goes to the state before, Forward to the cancel point)
			beginUndoGroup();
			boolean started = new StepwiseBrowserOpener(theActions, new ArrayList<String>(names), e, parent,
					// cancelled: the last browser opened so far has not arranged the desktop, catch up on it
					BrowserContentPane.this::catchUpLayout,
					() -> {
						endUndoGroup();
						UIUtil.invokeLater(4, () -> {
							rowsClosure.hAlignedPath.clear();
						});
					}).start();
			if (!started) {
				endUndoGroup();
			}
		}

		@Override
		public void print(Graphics g) {
			if (done > 0) {
				g.clipRect(getX() + 8, getY(), getWidth() - 8, getHeight());
			}
			super.print(g);
		}

		public void rowsCounted(long count, String countText, ActionListener itemAction, String name) {
			++done;
			if (count != 0) {
				todoList.add(itemAction);
				todoNames.add(name);
				todoCounts.add(countText == null ? "" : countText.trim());
			}
			int p = todo > 0? (100 * done) / todo : 0;
			if (done < todo) {
				setText(initText + p + "%");
			} else {
				setText("All non-empty (" + todoList.size() + ")");
				updateToolTip();
				setEnabled(true);
			}
		}

		/**
		 * Lists the tables to be opened in the tool tip.
		 */
		private void updateToolTip() {
			if (todoNames.isEmpty()) {
				setToolTipText(baseToolTip);
				return;
			}
			List<String> names = new ArrayList<String>(todoNames);
			Collections.sort(names, String::compareToIgnoreCase);
			StringBuilder sb = new StringBuilder("<html>" + UIUtil.toHTMLFragment(baseToolTip, 0) + "<hr>");
			for (int i = 0; i < names.size(); ++i) {
				int rest = names.size() - i;
				if (i >= MAX_TOOLTIP_ENTRIES && rest > 1) {
					sb.append("<font color=" + Colors.HTMLColor_707080 + "><i>" + rest + " more</i></font>");
					break;
				}
				sb.append(UIUtil.toHTMLFragment(names.get(i), 0) + "<br>");
			}
			setToolTipText(sb.append("</html>").toString());
		}

		public void setInitialText() {
			if (done >= todo) {
				setText("All non-empty (0)");
			} else {
				setText(initText);
			}
		}

	}

	private String currentSelectedRowCondition = "";

	/**
	 * Creates popup menu for navigation.
	 */
	public JPopupMenu createPopupMenu(final Row row, final int rowIndex, final int x, final int y, boolean navigateFromAllRows, boolean withSingleRow, boolean forColumnsTable) {
		return createPopupMenu(rowsTable, row, rowIndex, null, x, y, navigateFromAllRows, null, null, null, true, withSingleRow, forColumnsTable);
	}

	/**
	 * Creates popup menu for navigation.
	 *
	 * @param contextJTable the table in which the popup was triggered
	 * @param row the row at the popup position, or {@code null}
	 * @param rowIndex the index of the row at the popup position
	 * @param selectedRowsIndexes the set of currently selected row indices, or {@code null}
	 * @param x the x coordinate of the popup trigger
	 * @param y the y coordinate of the popup trigger
	 * @param navigateFromAllRows if {@code true}, navigation uses all rows rather than only the current row
	 * @param altCopyTCB alternative copy action, or {@code null}
	 * @param ealtCopyTCB extended alternative copy action, or {@code null}
	 * @param repaint runnable to repaint the table, or {@code null}
	 * @param withKeyStroke if {@code true}, adds keyboard shortcuts to menu items
	 * @param withSingleRow if {@code true}, adds single-row actions
	 * @param forColumnsTable if {@code true}, the popup is for the columns table view
	 * @return the popup menu
	 */
	public JPopupMenu createPopupMenu(final JTable contextJTable, final Row row, final int rowIndex, Set<Integer> selectedRowsIndexes, final int x, final int y, boolean navigateFromAllRows, Action altCopyTCB, Action ealtCopyTCB, final Runnable repaint, final boolean withKeyStroke, boolean withSingleRow, boolean forColumnsTable) {
		JMenuItem tableFilter = new JCheckBoxMenuItem("Table Filter");
		tableFilter.setIcon(UIUtil.scaleIcon(tableFilter, UIUtil.readImage("/filter.png")));
		tableFilter.setToolTipText("Filter the rows shown in this table browser.");
		if (withKeyStroke) {
			tableFilter.setAccelerator(KS_FILTER);
		} else {
			tableFilter.setVisible(false);
		}
		tableFilter.setSelected(isTableFilterEnabled);
		if (isLimitExceeded) {
			tableFilter.setForeground(Colors.Color_220_20_20);
			tableFilter.setIcon(getScaledWarnIcon());
			tableFilter.setToolTipText("Row limit exceeded. Filtering may be incomplete.");
		}
		tableFilter.addActionListener(new ActionListener() {
			@Override
			public void actionPerformed(ActionEvent e) {
				Component parent = null;
				Boolean oldForceAdjustRows = Desktop.forceAdjustRows;
				try {
					Desktop.forceAdjustRows = null;
					parent = SwingUtilities.getWindowAncestor(contextJTable);
					UIUtil.setWaitCursor(parent);
					isTableFilterEnabled = !isTableFilterEnabled;
					updateTableModel();
				} finally {
					UIUtil.resetWaitCursor(parent);
					Desktop.forceAdjustRows = oldForceAdjustRows;
				}
			}
		});

		List<String> assList = new ArrayList<String>();
		Map<String, Association> assMap = new HashMap<String, Association>();
		for (Association a : table.associations) {
			int n = 0;
			for (Association a2 : table.associations) {
				if (a.destination == a2.destination) {
					++n;
				}
			}
			char c = ' ';
			if (a.isIgnored()) {
				c = '4';
			} else if (a.isInsertDestinationBeforeSource()) {
				c = '1';
			} else if (a.isInsertSourceBeforeDestination()) {
				c = '2';
			} else {
				c = '3';
			}
			String name = c + a.getDataModel().getDisplayName(a.destination) + (n > 1 ? " (" + (a.reversed? a.reversalAssociation.getName() : a.getName()) + ")": "");
			assList.add(name);
			assMap.put(name, a);
		}
		Collections.sort(assList, String::compareToIgnoreCase);

		final Object context = new Object();
		AllNonEmptyItem allNonEmpty = new AllNonEmptyItem();

		JPopupMenu popup = new JScrollPopupMenu(true);
		popup = createNavigationMenu(popup, row, rowIndex, assList, assMap, "Parents", "1", navigateFromAllRows, 80, allNonEmpty, context);
		popup = createNavigationMenu(popup, row, rowIndex, assList, assMap, "Children", "2", navigateFromAllRows, 60, allNonEmpty, context);
		popup = createNavigationMenu(popup, row, rowIndex, assList, assMap, "Associated Rows", "3", navigateFromAllRows, 40, allNonEmpty, context);
		popup = createNavigationMenu(popup, row, rowIndex, assList, assMap, "Detached Rows", "4", navigateFromAllRows, 40, allNonEmpty, context);

		popup.addPopupMenuListener(new PopupMenuListener() {

			@Override
			public void popupMenuWillBecomeVisible(PopupMenuEvent e) {
			}

			@Override
			public void popupMenuWillBecomeInvisible(PopupMenuEvent e) {
				cancel();
			}

			@Override
			public void popupMenuCanceled(PopupMenuEvent e) {
				cancel();
			}

			private void cancel() {
				CancellationHandler.cancelSilently(context);
				PriorityBlockingQueue<RunnableWithPriority> runnableQueue = getRunnableQueue();
				if (runnableQueue == null) {
					CancellationHandler.reset(context);
				} else {
					runnableQueue.add(new RunnableWithPriority() {

						@Override
						public void run() {
							CancellationHandler.reset(context);
						}

						@Override
						public int getPriority() {
							return 0;
						}
					});
				}
			}
		});

		if (getQueryBuilderDialog() != null && /* SQL Console */
				!isPending && rows != null && !rows.isEmpty() && row == null) {
			popup.add(allNonEmpty);
			allNonEmpty.setInitialText();
		}
		if (getQueryBuilderDialog() != null /* SQL Console */
				) {
			JScrollC2Menu findPath = new JScrollC2Menu("Find Path to ...");
			findPath.setIcon(findPathIcon);
			findPath.setToolTipText("Find the shortest association path from this table to another table.");
			popup.add(findPath);
			initFindPathPopupMenu(findPath);
		}

		if (withSingleRow) {
			JMenuItem sel = null;
			JMenuItem det = new JMenuItem("Details");
			det.setIcon(detailsIcon);
			det.setToolTipText("Show all column values of this row in a detail view.");
			det.setEnabled(row != null);
			det.setName("selectRow");
			popup.insert(det, 0);
			popup.insert(new JSeparator(), 1);
			det.addActionListener(new ActionListener() {
				@Override
				public void actionPerformed(ActionEvent e) {
					openDetails(rowIndex, x, y);
				}
			});

			final RowOriginContext rowOriginContext = rowOriginContextFor(row);
			if (rowOriginContext != null) {
				final Row originRow = row;
				// the missing marker at the left edge already says it, no need for a window
				boolean notInSubset = isKnownNotInSubset(originRow);
				// a subject row is the start of the collection: there is no path to lay out
				boolean subjectRow = isKnownSubjectRow(originRow);

				JMenuItem origin = new JMenuItem(ROW_ORIGIN_TITLE);
				setMenuItemName(origin, "explain.png");
				origin.setToolTipText(notInSubset? ROW_ORIGIN_NOT_IN_SUBSET_TOOLTIP : ROW_ORIGIN_TOOLTIP);
				origin.setEnabled(!notInSubset);
				origin.addActionListener(new ActionListener() {
					@Override
					public void actionPerformed(ActionEvent e) {
						openRowOrigin(originRow, rowOriginContext);
					}
				});
				popup.insert(origin, 1);

				// with more than one row selected the ways of all of them are laid out, as the script
				// items above do their work for all of them
				final List<Row> pathRows = new ArrayList<Row>();
				if (selectedRowsIndexes != null && selectedRowsIndexes.size() > 1) {
					for (Integer si: selectedRowsIndexes) {
						if (si >= 0 && si < rows.size()) {
							pathRows.add(rows.get(si));
						}
					}
				}
				boolean severalRows = pathRows.size() > 1;
				if (!severalRows) {
					pathRows.clear();
					pathRows.add(originRow);
				}
				// enabled as soon as one of them has a way; the others drop out while it runs
				boolean anyWithPath = false;
				for (Row r: pathRows) {
					if (!isKnownNotInSubset(r) && !isKnownSubjectRow(r)) {
						anyWithPath = true;
						break;
					}
				}

				JMenuItem originPath = new JMenuItem(ROW_ORIGIN_PATH_TITLE
						+ (severalRows? " (" + pathRows.size() + " selected rows)" : ""));
				setMenuItemName(originPath, "source.png");
				originPath.setToolTipText(severalRows? ROW_ORIGIN_PATH_TOOLTIP
						: notInSubset? ROW_ORIGIN_NOT_IN_SUBSET_TOOLTIP
						: subjectRow? ROW_ORIGIN_PATH_SUBJECT_TOOLTIP : ROW_ORIGIN_PATH_TOOLTIP);
				originPath.setEnabled(anyWithPath);
				originPath.addActionListener(new ActionListener() {
					@Override
					public void actionPerformed(ActionEvent e) {
						openRowOriginPathFor(pathRows, rowOriginContext);
					}
				});
				popup.insert(originPath, 2);
			}

			final List<JMenuItem> compareItems = addCompareMenuItems(popup, rowOriginContext != null? 3 : 1, row, selectedRowsIndexes);

			if (!(table instanceof SqlStatementTable) || resultSetType != null) {
				if (popup.getComponentCount() > 0) {
					popup.add(new JSeparator());
				}

				final List<Row> toSelect = new ArrayList<Row>();
				if (row != null && !row.nonEmptyRowId.isEmpty() && rows != null) {
					for (Row r: rows) {
						if (!r.nonEmptyRowId.isEmpty() && rowsClosure.currentClosureRootID.contains(r.nonEmptyRowId)) {
							toSelect.add(r);
						}
					}
				}
				if (row != null && !toSelect.contains(row)) {
					toSelect.clear();
					toSelect.add(row);
				}
				if (!currentSelectedRowCondition.equals("") && rows != null &&
						(rows.size() == 1 || toSelect.size() == rows.size())) {
					JMenuItem sr = new JMenuItem(rows.size() == 1? "Deselect Row" : ("Deselect Rows (" + rows.size() + ")"));
					sr.setIcon(selectIcon);
					sr.setToolTipText("Remove these rows from the current row selection.");
					sr.setEnabled(row != null);
					popup.insert(sr, 0);
					sr.addActionListener(new ActionListener() {
						@Override
						public void actionPerformed(ActionEvent e) {
							andCondition.setSelectedItem("");
						}
					});
				} else {
					JMenuItem sr = new JMenuItem(toSelect.size() <= 1? "Select Row" : ("Select Rows (" + toSelect.size() + ")"));
					sel = sr;
					sr.setIcon(selectIcon);
					sr.setToolTipText("Add these rows to the current row selection.");
					sr.setEnabled(row != null && rows != null && rows.size() > 0 && !row.rowId.isEmpty());
					popup.insert(sr, 0);
					sr.addActionListener(new ActionListener() {
						@Override
						public void actionPerformed(ActionEvent e) {
							selectRow(toSelect);
						}
					});
				}

				JMenu sql = new JMenu("Create SQL");
				sql.setIcon(genSQLIcon);
				sql.setToolTipText("Generate SQL statements (Update/Insert/Delete) for this row.");
				final String rowName = row != null? (!(table instanceof SqlStatementTable)? dataModel.getDisplayName(table) + "(" + SqlUtil.replaceAliases(row.rowId, null, null) + ")" : "") : "";
				JMenuItem update = new JMenuItem("Update");
				update.setToolTipText("Generate an UPDATE statement for the row(s).");
				sql.add(update);
				update.addActionListener(new ActionListener() {
					@Override
					public void actionPerformed(ActionEvent e) {
						openSQLDialog("Update Row " + rowName, x, y, SQLDMLBuilder.buildUpdate(table, toSelect, true, session));
					}
				});
				JMenuItem insert = new JMenuItem("Insert");
				insert.setToolTipText("Generate an INSERT statement for the row(s).");
				sql.add(insert);
				insert.addActionListener(new ActionListener() {
					@Override
					public void actionPerformed(ActionEvent e) {
						openSQLDialog("Insert Row " + rowName, x, y, SQLDMLBuilder.buildInsert(table, toSelect, true, session));
					}
				});
				JMenuItem insertNewRow = createInsertChildMenu(toSelect, x, y);
				insertNewRow.setToolTipText("Generate an INSERT statement for a new child row.");
				sql.add(insertNewRow);
				JMenuItem delete = new JMenuItem("Delete");
				delete.setToolTipText("Generate a DELETE statement for the row(s).");
				sql.add(delete);
				delete.addActionListener(new ActionListener() {
					@Override
					public void actionPerformed(ActionEvent e) {
						openSQLDialog("Delete Row " + rowName, x, y, SQLDMLBuilder.buildDelete(table, toSelect, true, session));
					}
				});
				insert.setEnabled(resultSetType == null);
				update.setEnabled(resultSetType == null);
				delete.setEnabled(resultSetType == null);
				if (getQueryBuilderDialog() == null || row == null) {
					JMenu script;
					if (getQueryBuilderDialog() == null) {
						popup.removeAll();
						if (sel != null) {
//							popup.add(sel);
						}
						popup.add(det);
						popup.add(new JSeparator());
						script = new JMenu("Create SQL");
						script.setIcon(genSQLIcon);
						script.setToolTipText("Generate SQL statements (Update/Insert/Delete) for this row.");
						popup.add(script);
						for (JMenuItem item: compareItems) {
							popup.add(item);
						}
					} else {
						script = sql;
						sql.removeAll();
						popup.add(sql);
					}
					if (table.getName() == null) {
						script.setEnabled(false);
					} else {
						final String tableName = dataModel.getDisplayName(table);
						if (row != null) {
							script.add(update);
							script.add(insert);
							script.add(insertNewRow);
							script.add(delete);
							script.add(new JSeparator());
						}
						String suffix = " (all rows)";
						Set<Row> sRows = new HashSet<>(rows);
						if (selectedRowsIndexes != null && selectedRowsIndexes.size() > 1) {
							suffix = " (" + selectedRowsIndexes.size() + " selected rows)";
							sRows = new HashSet<>();
							for (Integer i: selectedRowsIndexes) {
								sRows.add(rows.get(i));
							}
						}
						Set<Row> fsRows = sRows;
						JMenuItem updates = new JMenuItem("Updates" + suffix);
						updates.setToolTipText("Generate UPDATE statements for the row(s).");
						script.add(updates);
						updates.addActionListener(new ActionListener() {
							@Override
							public void actionPerformed(ActionEvent e) {
								openSQLDialog("Update " + tableName, x, y,  new Object() { @Override
								public String toString() { return SQLDMLBuilder.buildUpdate(table, sortedAndFiltered(fsRows, rows), false, session); }});
							}
						});
						JMenuItem inserts = new JMenuItem("Inserts" + suffix);
						inserts.setToolTipText("Generate INSERT statements for the row(s).");
						script.add(inserts);
						inserts.addActionListener(new ActionListener() {
							@Override
							public void actionPerformed(ActionEvent e) {
								openSQLDialog("Insert Into " + tableName, x, y, new Object() { @Override
								public String toString() { return SQLDMLBuilder.buildInsert(table, sortedAndFiltered(fsRows, rows), false, session); }});
							}
						});
						JMenuItem deletes = new JMenuItem("Deletes" + suffix);
						deletes.setToolTipText("Generate DELETE statements for the row(s).");
						script.add(deletes);
						deletes.addActionListener(new ActionListener() {
							@Override
							public void actionPerformed(ActionEvent e) {
								openSQLDialog("Delete from " + tableName, x, y,  new Object() { @Override
								public String toString() { return SQLDMLBuilder.buildDelete(table, sortedAndFiltered(fsRows, rows), false, session); }
								});
							}
						});
						boolean hasPK = !rowIdSupport.getPrimaryKey(table).getColumns().isEmpty();
						if (!hasPK) {
							delete.setEnabled(false);
						}
						inserts.setEnabled(rows != null && rows.size() > 0);
						updates.setEnabled(rows != null && hasPK && rows.size() > 0);
						deletes.setEnabled(rows != null && hasPK && rows.size() > 0);
					}
				} else {
					popup.add(new JSeparator(), 2);
					popup.add(sql, 3);
				}
			}
//			if (copyTCB != null) {
//				popup.add(new JSeparator());
//				popup.add(copyTCB);
//				popup.add(new JSeparator());
//			}
			if (BrowserContentPane.this.getQueryBuilderDialog() == null) { // SQL Console
				JMenuItem copyItem = new JMenuItem("Copy");
				copyItem.setAccelerator(KS_COPY_TO_CLIPBOARD);
				copyItem.setIcon(copyIcon);
				copyItem.setToolTipText("Copy the selected rows to the clipboard.");
				copyItem.addActionListener(e -> {
					if (altCopyTCB != null) {
						altCopyTCB.actionPerformed(e);
					} else {
						copyAction.actionPerformed(e);
					}
				});
				popup.add(copyItem);
				JMenuItem ecopyItem = new JMenuItem("Extended Copy...");
				ecopyItem.setAccelerator(KS_ECOPY_TO_CLIPBOARD);
				ecopyItem.setIcon(ecopyIcon);
				ecopyItem.setToolTipText("Copy the selected rows to the clipboard, with additional formatting options.");
				ecopyItem.addActionListener(e -> {
					if (ealtCopyTCB != null) {
						ealtCopyTCB.actionPerformed(e);
					} else {
						ecopyAction.actionPerformed(e);
					}
				});
				popup.add(ecopyItem);
				JMenuItem saveCsvItem = new JMenuItem("Save as CSV...");
				saveCsvItem.setIcon(UIUtil.scaleIcon(saveCsvItem, UIUtil.readImage("/save.png")));
				saveCsvItem.setToolTipText("Saves all rows of the result as CSV file (as shown: columns, order, filter).");
				saveCsvItem.addActionListener(e -> saveAsCsv());
				popup.add(saveCsvItem);
			}
			if (!withSingleRow ||
					BrowserContentPane.this.getQueryBuilderDialog() == null // SQL Console
					) {
				if (BrowserContentPane.this.getQueryBuilderDialog() == null // SQL Console
					&& altCopyTCB == null
						) {
					popup.add(new JSeparator());
				}
				if (BrowserContentPane.this.getQueryBuilderDialog() != null) {
					JMenuItem findItem = new JMenuItem("Find...");
					findItem.setToolTipText("Full text search across all columns.");
					findItem.addActionListener(e -> fullTextSearchPanel.open());
					findItem.setAccelerator(KS_FIND);
					popup.add(findItem);
					popup.add(new JSeparator());
				}
				popup.add(tableFilter);
				JCheckBoxMenuItem editMode = new JCheckBoxMenuItem("Edit Mode");
				setMenuItemName(editMode, "editdetailsitem.png");
				editMode.setToolTipText("Toggle inline editing of cell values in this table browser.");
				editMode.setEnabled(isTableEditable(table));
				if (withKeyStroke) {
					editMode.setAccelerator(KS_EDIT);
				}
				editMode.setSelected(isEditMode);
				editMode.addActionListener(new ActionListener() {
					@Override
					public void actionPerformed(ActionEvent e) {
						toggleEditMode(repaint);
					}
				});
				popup.add(editMode);
				popup.add(new JSeparator());
				popup.add(createFindColumnMenuItem(x, y, contextJTable));
			}
		}

		if (row != null && getQueryBuilderDialog() != null /* SQL Console */) {
			popup.add(new JSeparator());
			JMenu tableMenu = new JMenu(table == null ? "Menu" : dataModel.getDisplayName(table));
			tableMenu.setIcon(menuIcon);
			tableMenu.setToolTipText("All available actions for this table browser (applied to all rows, not only to the selected ones).");
			popup.add(tableMenu);
			for (Component comp: createPopupMenu(null, -1, 0, 0, false, false, false).getComponents()) {
				tableMenu.add(comp);
			}
			popup.add(new JSeparator());
			for (Component comp: createSqlPopupMenu(0, x, y, false, BrowserContentPane.this).getComponents()) {
				tableMenu.add(comp);
			}
		}

		return popup;
	}

	private void initFindPathPopupMenu(JScrollC2Menu findPath) {
		Set<Table> closure = new TreeSet<Table>((a, b) -> dataModel.getDisplayName(a).compareToIgnoreCase(dataModel.getDisplayName(b)));
		Map<Table, Integer> distances = new HashMap<>();
		closure.addAll(table.closure(new HashSet<>(), distances));
		closure.remove(table);
		if (closure.isEmpty()) {
			findPath.setEnabled(false);
		} if (getRowBrowser().internalFrame == null || !getRowBrowser().internalFrame.isSelected()) {
			findPath.setVisible(false);
		} else {
			closure.forEach(table -> {
				JMenuItem menuItem = new JMenuItem(dataModel.getDisplayName(table));
				menuItem.addActionListener(e -> {
					findPathTo(table);
				});
				findPath.add(menuItem);
				JLabel distLabel = new JLabel("\u25B4 " + distances.get(table));
				distLabel.setForeground(Colors.Color_0_0_255);
				distLabel.setToolTipText("Distance to Table \"" + dataModel.getDisplayName(BrowserContentPane.this.table) + "\".");
				findPath.add(distLabel);
			});
		}
	}

	private JMenuItem createFindColumnMenuItem(final int x, final int y, final JTable contextJTable) {
		final JMenuItem menuItem = new JMenuItem("Find Column...");
		menuItem.setIcon(UIUtil.scaleIcon(menuItem, findColumnIcon1));
		menuItem.setToolTipText("Find and jump to a column by name.");
		menuItem.addActionListener(new ActionListener() {
			@Override
			public void actionPerformed(ActionEvent e) {
				findColumns(x, y, contextJTable, sortColumnsCheckBox.isSelected(), null);
			}
		});
		return menuItem;
	}

	/**
	 * Creates popup menu for SQL.
	 */
	public JPopupMenu createSqlPopupMenu(final int rowIndex, final int x, final int y, boolean forNavTree, final Component parentComponent) {
		JPopupMenu popup = new JScrollPopupMenu(true);

		JMenuItem rebase = new JMenuItem("Start Navigation here");
		setMenuItemName(rebase, "startnav.png");
		rebase.setToolTipText("Make this table browser the starting point for further navigation.");
		popup.add(rebase);
		rebase.setEnabled(getParentBrowser() != null);
		rebase.addActionListener(new ActionListener() {
			@Override
			public void actionPerformed(ActionEvent e) {
				rebase();
			}
		});
		userActions.forEach(action -> {
			JMenuItem uaItem = new JMenuItem(action.description);
			if ("Align Horizontally".equals(action.description)) {
				uaItem.setIcon(UIUtil.scaleIcon(uaItem, UIUtil.readImage("/anchor_32.png")));
			}
			uaItem.setToolTipText(action.tooltip);
			popup.add(uaItem);
			uaItem.setEnabled(action.isApplicable.get());
			uaItem.addActionListener(new ActionListener() {
				@Override
				public void actionPerformed(ActionEvent e) {
					action.action.run();
				}
			});
		});
		popup.add(new JSeparator());
		JMenuItem qb = new JMenuItem("Query Builder");
		setMenuItemName(qb, "querybuilder.png");
		qb.setToolTipText("Open the visual SQL Query Builder for this table.");
		qb.setAccelerator(KS_QUERYBUILDER);
		popup.add(qb);
		qb.addActionListener(new ActionListener() {
			@Override
			public void actionPerformed(ActionEvent e) {
				openQueryBuilder(false);
			}
		});
		JMenuItem sqlConsole = new JMenuItem("SQL Console");
		setMenuItemName(sqlConsole, "runall.png");
		sqlConsole.setToolTipText("Open a SQL Console for this table.");
		sqlConsole.setAccelerator(KS_SQLCONSOLE);
		popup.add(sqlConsole);
		sqlConsole.addActionListener(new ActionListener() {
			@Override
			public void actionPerformed(ActionEvent e) {
				openQueryBuilder(true);
			}
		});
		JMenu sqlDml = new JMenu("Create SQL");
		sqlDml.setIcon(genSQLIcon);
		sqlDml.setToolTipText("Generate SQL statements (Update/Insert/Delete) for this row.");
		popup.add(sqlDml);
		final String tableName = dataModel.getDisplayName(table);
		JMenuItem update = new JMenuItem(rows.size() == 1? "Update" : "Updates");
		update.setToolTipText("Generate an UPDATE statement for the row(s).");
		sqlDml.add(update);
		update.addActionListener(new ActionListener() {
			@Override
			public void actionPerformed(ActionEvent e) {
				openSQLDialog("Update " + tableName, x, y,  new Object() { @Override
				public String toString() { return SQLDMLBuilder.buildUpdate(table, sortedAndFiltered(rows), rows.size() == 1, session); }});
			}
		});
		JMenuItem insert = new JMenuItem(rows.size() == 1? "Insert" : "Inserts");
		insert.setToolTipText("Generate an INSERT statement for the row(s).");
		sqlDml.add(insert);
		insert.addActionListener(new ActionListener() {
			@Override
			public void actionPerformed(ActionEvent e) {
				openSQLDialog("Insert Into " + tableName, x, y, new Object() { @Override
				public String toString() { return SQLDMLBuilder.buildInsert(table, sortedAndFiltered(rows), rows.size() == 1, session); }});
			}
		});
		JMenuItem insertNewRow = createInsertChildMenu(sortedAndFiltered(rows), x, y);
		insertNewRow.setToolTipText("Generate an INSERT statement for a new child row.");
		sqlDml.add(insertNewRow);
		JMenuItem delete = new JMenuItem(rows.size() == 1? "Delete" : "Deletes");
		delete.setToolTipText("Generate a DELETE statement for the row(s).");
		sqlDml.add(delete);
		delete.addActionListener(new ActionListener() {
			@Override
			public void actionPerformed(ActionEvent e) {
				openSQLDialog("Delete from " + tableName, x, y,  new Object() { @Override
				public String toString() { return SQLDMLBuilder.buildDelete(table, sortedAndFiltered(rows), rows.size() == 1, session); }});
			}
		});
		boolean hasPK = !rowIdSupport.getPrimaryKey(table).getColumns().isEmpty();
		insert.setEnabled(rows.size() > 0);
		update.setEnabled(hasPK && rows.size() > 0);
		delete.setEnabled(hasPK && rows.size() > 0);
		// all rows (the row context menu compares the selected ones)
		popup.add(createCompareAllRowsMenu());
		if (getQueryBuilderDialog() != null) { // !SQL Console (it has the result tab "Pivot")
			JMenuItem pivot = new JMenuItem("Pivot...");
			pivot.setToolTipText("Shows a pivot table (cross table) of the rows of this table browser in a separate window.");
			pivot.setIcon(PivotIcon.forMenu(pivot));
			pivot.addActionListener(e -> openPivot());
			popup.add(pivot);
		}

		popup.add(new JSeparator());
		JMenuItem exportData = new JMenuItem("Export Data from here");
		exportData.setToolTipText("Export (or Delete) Data from here");
		exportData.setIcon(exportIcon);
		popup.add(exportData);
		exportData.addActionListener(new ActionListener() {
			@Override
			public void actionPerformed(ActionEvent e) {
				openExtractionModelEditor(true);
			}
		});

		JMenuItem extractionModel = new JMenuItem("Create Extraction Model");
		extractionModel.setIcon(subsetIcon);
		extractionModel.setToolTipText("Create a subsetting extraction model with this table as subject.");
		popup.add(extractionModel);
		extractionModel.addActionListener(new ActionListener() {
			@Override
			public void actionPerformed(ActionEvent e) {
				openExtractionModelEditor(false);
			}
		});

		popup.add(new JSeparator());
		JMenuItem snw = new JMenuItem("Show in new Window");
		setMenuItemName(snw, "showinnewwindow.png");
		snw.setToolTipText("Open this table browser in a separate window.");
		popup.add(snw);
		snw.addActionListener(new ActionListener() {
			@Override
			public void actionPerformed(ActionEvent e) {
				showInNewWindow();
			}
		});

		JMenuItem m = new JMenuItem("Hide (Minimize)");
		m.setIcon(minimizeIcon);
		m.setToolTipText("Minimize this table browser.");
		popup.add(m);
		m.addActionListener(new ActionListener() {
			@Override
			public void actionPerformed(ActionEvent e) {
				onHide();
			}
		});
		m = new JMenuItem("Close");
		m.setIcon(UIUtil.scaleIcon(m, UIUtil.readImage("/buttoncancel.png")));
		m.setToolTipText("Close this table browser.");
		popup.add(m);
		m.addActionListener(new ActionListener() {
			@Override
			public void actionPerformed(ActionEvent e) {
				if (closeWithChildren(parentComponent)) {
					onLayoutChanged();
				}
			}
		});
		popup.add(new JSeparator());
		if (!forNavTree) {
			JMenuItem findItem = new JMenuItem("Find...");
			findItem.setIcon(UIUtil.scaleIcon(findItem, UIUtil.readImage("/findcolumn2.png")));
			findItem.setToolTipText("Full text search across all columns.");
			findItem.addActionListener(e -> fullTextSearchPanel.open());
			findItem.setAccelerator(KS_FIND);
			findItem.setEnabled(singleRowDetailsView == null);
			popup.add(findItem);

			JMenuItem copyItem = new JMenuItem("Copy");
			copyItem.setAccelerator(KS_COPY_TO_CLIPBOARD);
			copyItem.setIcon(copyIcon);
			copyItem.setToolTipText("Copy the selected rows to the clipboard.");
			copyItem.addActionListener(e -> copyAction.actionPerformed(e));
			popup.add(copyItem);
			JMenuItem ecopyItem = new JMenuItem("Extended Copy...");
			ecopyItem.setAccelerator(KS_ECOPY_TO_CLIPBOARD);
			ecopyItem.setIcon(ecopyIcon);
			ecopyItem.setToolTipText("Copy the selected rows to the clipboard, with additional formatting options.");
			ecopyItem.addActionListener(e -> ecopyAction.actionPerformed(e));
			popup.add(ecopyItem);

			popup.add(new JSeparator());
			JMenuItem tableFilter = new JCheckBoxMenuItem("Table Filter");
			tableFilter.setIcon(UIUtil.scaleIcon(tableFilter, UIUtil.readImage("/filter.png")));
			tableFilter.setToolTipText("Filter the rows shown in this table browser.");
			tableFilter.setAccelerator(KS_FILTER);
			tableFilter.setSelected(isTableFilterEnabled);
			if (isLimitExceeded) {
				tableFilter.setForeground(Colors.Color_220_20_20);
				tableFilter.setIcon(getScaledWarnIcon());
				tableFilter.setToolTipText("Row limit exceeded. Filtering may be incomplete.");
			}
			tableFilter.addActionListener(new ActionListener() {
				@Override
				public void actionPerformed(ActionEvent e) {
					Component parent = null;
					Boolean oldForceAdjustRows = Desktop.forceAdjustRows;
					try {
						Desktop.forceAdjustRows = null;
						parent = SwingUtilities.getWindowAncestor(parentComponent);
						UIUtil.setWaitCursor(parent);
						isTableFilterEnabled = !isTableFilterEnabled;
						updateTableModel();
					} finally {
						UIUtil.resetWaitCursor(parent);
						Desktop.forceAdjustRows = oldForceAdjustRows;
					}
				}
			});
			popup.add(tableFilter);
			JCheckBoxMenuItem editMode = new JCheckBoxMenuItem("Edit Mode");
			setMenuItemName(editMode, "editdetailsitem.png");
			editMode.setToolTipText("Toggle inline editing of cell values in this table browser.");
			editMode.setEnabled(isTableEditable(table));
			editMode.setAccelerator(KS_EDIT);
			editMode.setSelected(isEditMode);
			editMode.addActionListener(new ActionListener() {
				@Override
				public void actionPerformed(ActionEvent e) {
					Boolean oldForceAdjustRows = Desktop.forceAdjustRows;
					try {
						Desktop.forceAdjustRows = null;
						setEditMode(!isEditMode);
						updateTableModel();
					} finally {
						Desktop.forceAdjustRows = oldForceAdjustRows;
					}
				}
			});
			popup.add(editMode);
			popup.add(new JSeparator());
			popup.add(createFindColumnMenuItem(x, y, rowsTable));
		}

		// asks for the selected row: this menu belongs to the table browser, not to a row. It is
		// the one the anchor panel turns into buttons, see DataBrowser.addAdditionalActions, and
		// it comes last so that its button is the last one of that bar. Outside the forNavTree
		// branch above, so that the thumbnail layout gets it too.
		final RowOriginContext sqlRowOriginContext = rowOriginContextForTable();
		if (sqlRowOriginContext != null) {
			final Row selectedRow = singleSelectedRow();
			boolean notInSubset = isKnownNotInSubset(selectedRow);
			boolean subjectRow = isKnownSubjectRow(selectedRow);
			boolean originEnabled = selectedRow != null && !notInSubset;

			JMenuItem origin = new JMenuItem(ROW_ORIGIN_TITLE);
			setMenuItemName(origin, "explain.png");
			origin.setToolTipText(selectedRow == null? ROW_ORIGIN_NO_ROW_TOOLTIP
					: notInSubset? ROW_ORIGIN_NOT_IN_SUBSET_TOOLTIP : ROW_ORIGIN_TOOLTIP);
			origin.setEnabled(originEnabled);
			popup.add(new JSeparator());
			popup.add(origin);
			origin.addActionListener(new ActionListener() {
				@Override
				public void actionPerformed(ActionEvent e) {
					openRowOrigin(selectedRow, sqlRowOriginContext);
				}
			});

			// the way is laid out for all selected rows, not only for a single one
			final List<Row> pathRows = rowsForOriginPath();
			boolean severalRows = pathRows.size() > 1;
			// enabled as soon as one of them has a way; the others drop out while it runs
			boolean anyWithPath = false;
			for (Row r: pathRows) {
				if (!isKnownNotInSubset(r) && !isKnownSubjectRow(r)) {
					anyWithPath = true;
					break;
				}
			}

			JMenuItem originPath = new JMenuItem(ROW_ORIGIN_PATH_TITLE
					+ (severalRows? " (" + pathRows.size() + " selected rows)" : ""));
			setMenuItemName(originPath, "source.png");
			// the anchor bar takes the tool tip as the explanation of its button, not the text, so
			// the number of rows has to be in there as well
			originPath.setToolTipText(pathRows.isEmpty()? ROW_ORIGIN_PATH_NO_ROW_TOOLTIP
					: severalRows? ROW_ORIGIN_PATH_ROWS_TOOLTIP_1 + pathRows.size() + ROW_ORIGIN_PATH_ROWS_TOOLTIP_2
					: notInSubset? ROW_ORIGIN_NOT_IN_SUBSET_TOOLTIP
					: subjectRow? ROW_ORIGIN_PATH_SUBJECT_TOOLTIP : ROW_ORIGIN_PATH_TOOLTIP);
			originPath.setEnabled(anyWithPath);
			popup.add(originPath);
			originPath.addActionListener(new ActionListener() {
				@Override
				public void actionPerformed(ActionEvent e) {
					openRowOriginPathFor(pathRows, sqlRowOriginContext);
				}
			});
		}
		return popup;
	}

	private void setMenuItemName(JMenuItem item, String iconName) {
		item.setIcon(UIUtil.scaleIcon(item, UIUtil.readImage("/" + iconName)));
		item.setName("icon:/" + iconName);
	}

	protected boolean isTableEditable(Table theTable) {
		return resultSetType != null || !rowIdSupport.getPrimaryKey(theTable).getColumns().isEmpty();
	}

	/**
	 * Closes this pane and all its child browsers, asking for confirmation if there are sub-nodes.
	 *
	 * @param parentComponent the parent component for any confirmation dialog
	 * @return {@code true} if the pane was closed
	 */
	public boolean closeWithChildren(Component parentComponent) {
		int count = countSubNodes(this);
		Component parent = SwingUtilities.getWindowAncestor(this);
		if (parent == null) {
			parent = BrowserContentPane.this;
		}
		boolean closeThisToo = true;
		if (count > 1) {
			int o = JOptionPane.showOptionDialog(parentComponent, "Which tables do you want to close?", "Close",
					JOptionPane.YES_NO_OPTION, JOptionPane.QUESTION_MESSAGE, null,
					new Object[] {
							"Only this table",
							"This and related tables (" + (count) + ")",
							"Related tables (" + (count - 1) + ")"
					},
					null);
			if (o == 0) {
				UIUtil.setWaitCursor(parent);
				try {
					close();
				} finally {
					UIUtil.resetWaitCursor(parent);
				}
				return true;
			}
			if (o == 1) {
				closeThisToo = true;
			} else if (o == 2) {
				closeThisToo = false;
			} else {
				return false;
			}
		}
		UIUtil.setWaitCursor(parent);
		try {
			closeSubTree(BrowserContentPane.this, closeThisToo);
		} finally {
			UIUtil.resetWaitCursor(parent);
		}
		return true;
	}

	private int countSubNodes(BrowserContentPane cp) {
		int count = 0;
		for (RowBrowser c: cp.getChildBrowsers()) {
			count += countSubNodes(c.browserContentPane);
		}
		return count + 1;
	}

	protected void closeSubTree(BrowserContentPane cp, boolean closeThisToo) {
		for (RowBrowser c: cp.getChildBrowsers()) {
			closeSubTree(c.browserContentPane, true);
		}
		if (closeThisToo) {
			cp.close();
		}
	}

	private JMenu createInsertChildMenu(List<Row> parents, final int x, final int y) {
		JScrollMenu insertNewRow = new JScrollMenu("Insert Child");
		if (parents == null || parents.isEmpty() || parents.size() > 1 || table == null || table.getName() == null) {
			insertNewRow.setEnabled(false);
			return insertNewRow;
		}
		List<Association> tableAssociations = table.associations;

		if (tableAssociations.isEmpty()) {
			// artificial table from SQL Console?
			Table t = dataModel.getTable(table.getName());
			if (t == null) {
				insertNewRow.setEnabled(false);
				return insertNewRow;
			}
			tableAssociations = t.associations;
		}

		List<Association> assocs = new ArrayList<Association>();
		Map<Association, List<Row>> children = new HashMap<Association, List<Row>>();

		if (tableAssociations != null) {
			for (Association association: tableAssociations) {
				List<Row> child = createNewRow(parents, table, association);
				if (child != null && !child.isEmpty()) {
					assocs.add(association);
					children.put(association, child);
				}
			}
		}
		Collections.sort(assocs, new Comparator<Association>() {
			@Override
			public int compare(Association a, Association b) {
				String dNameA = dataModel.getDisplayName(a.destination);
				String dNameB = dataModel.getDisplayName(b.destination);
				return dNameA.compareTo(dNameB);
			}
		});
		for (int i = 0; i < assocs.size(); ++i) {
			final Association association = assocs.get(i);
			Association pred = i > 0? assocs.get(i - 1) : null;
			Association succ = i < assocs.size() - 1? assocs.get(i + 1) : null;
			final String dName = dataModel.getDisplayName(association.destination);
			JMenuItem item;
			if (pred != null && pred.destination == association.destination || succ != null && succ.destination == association.destination) {
				item = new JMenuItem(dName + " on " + association.getName());
			} else {
				item = new JMenuItem(dName);
			}
			final List<Row> child = children.get(association);
			item.addActionListener(new ActionListener() {
				@Override
				public void actionPerformed(ActionEvent e) {
					openSQLDialog("Insert Child into " + dName, x, y, SQLDMLBuilder.buildInsert(association.destination, child, true, session));
				}
			});
			insertNewRow.add(item);
		}

		insertNewRow.setEnabled(!assocs.isEmpty());
		return insertNewRow;
	}

	void openExtractionModelEditor(boolean doExport) {
		Component parent = SwingUtilities.getWindowAncestor(this);
		if (parent == null) {
			parent = this;
		}
		UIUtil.setWaitCursor(parent);
		try {
			String file;
			String ts = new SimpleDateFormat("HH-mm-ss-SSS", Locale.ENGLISH).format(new Date());

			Table stable = table;
			String subjectCondition;

			QueryBuilderDialog.Relationship root = createQBRelations(false);
			Collection<Association> restrictedAssociations = new HashSet<Association>();
			Collection<Association> restrictedDependencies = new HashSet<Association>();
			Collection<RestrictionDefinition> restrictedDependencyDefinitions = new HashSet<RestrictionDefinition>();
			List<RestrictionDefinition> restrictionDefinitions = createRestrictions(root, stable, restrictedAssociations, restrictedDependencies, restrictedDependencyDefinitions);

//			if (!restrictedDependencies.isEmpty()) {
				Set<String> parents = new TreeSet<String>(String::compareToIgnoreCase);
				for (Association association: restrictedDependencies) {
					parents.add(dataModel.getDisplayName(association.destination));
				}

				final SbEDialog sbEDialog = new SbEDialog(SwingUtilities.getWindowAncestor(this),
						(doExport? "Export rows and related rows from \"" : "Create Extraction Model for Subject \"") + dataModel.getDisplayName(stable) + "\".", (parents.isEmpty()? "" : ("\n\n" + parents.size() + " parent tables not included.")));
				if (doExport) {
					sbEDialog.setTitle("Export Data");
				}
				sbEDialog.regardButton.setVisible(!parents.isEmpty());
				sbEDialog.dispose();
				DefaultTreeCellRenderer renderer = new DefaultTreeCellRenderer() {
					@Override
					public Component getTreeCellRendererComponent(JTree tree, Object value, boolean sel, boolean expanded, boolean leaf, int row,
							boolean hasFocus) {
						Component result = super.getTreeCellRendererComponent(tree, value, sel, expanded, leaf, row, hasFocus);
						if (value instanceof DefaultMutableTreeNode) {
							if (!(((DefaultMutableTreeNode) value).getUserObject() instanceof String)) {
								if (result instanceof JLabel) {
									((JLabel) result).setForeground(Colors.Color_255_0_0);
								}
							}
						}
						return result;
					}
				};
				renderer.setOpenIcon(null);
				renderer.setLeafIcon(null);
				renderer.setClosedIcon(null);
				sbEDialog.browserTree.setCellRenderer(renderer);
				int[] count = new int[] { 0 };
				DefaultTreeModel treeModel = new DefaultTreeModel(addChildNodes(this, restrictedDependencies, count));
				sbEDialog.browserTree.setModel(treeModel);
				for (int i = 0; i < count[0]; ++i) {
					sbEDialog.browserTree.expandRow(i);
				}
				sbEDialog.browserTree.scrollRowToVisible(0);
				sbEDialog.browserTree.getSelectionModel().addTreeSelectionListener(new TreeSelectionListener() {
					@Override
					public void valueChanged(TreeSelectionEvent e) {
						sbEDialog.browserTree.getSelectionModel().clearSelection();
					}
				});
				sbEDialog.grabFocus();
				sbEDialog.setVisible(true);

				if (!sbEDialog.ok) {
					return;
				}
				if (sbEDialog.regardButton.isSelected()) {
					restrictionDefinitions.removeAll(restrictedDependencyDefinitions);
					for (Association a: restrictedDependencies) {
						disableDisregardedNonParentsOfDestination(a, restrictedAssociations, restrictionDefinitions);
					}
				}
//			}

			subjectCondition = root.whereClause;
			if (doExport && (getParentBrowser() != null /* || isLimitExceeded */)) {
				subjectCondition = root.whereClause;
				if (subjectCondition != null) {
					subjectCondition = subjectCondition.replace('\r', ' ').replace('\n', ' ');
				}
				StringBuilder sb = new StringBuilder();
				boolean f = true;
				for (Row row: rows) {
					if (f) {
						f = false;
					} else {
						sb.append(" or ");
					}
					sb.append("(" + row.rowId + ")");
				}

				if (subjectCondition != null && subjectCondition.trim().length() > 0) {
					subjectCondition = "(" + subjectCondition + ") and (" + sb + ")";
				} else {
					subjectCondition = sb.toString();
				}
			}
			if (subjectCondition == null) {
				subjectCondition = "";
			}
//			if (doExport && isLimitExceeded && rows != null && !rows.isEmpty()) {
//				StringBuilder sb = new StringBuilder();
//				boolean f = true;
//				for (Row row: rows) {
//					if (f) {
//						f = false;
//					} else {
//						sb.append(" or ");
//					}
//					sb.append("(" + row.rowId + ")");
//				}
//				subjectCondition = sb.toString();
//			}
			subjectCondition = SqlUtil.replaceAliases(subjectCondition, "T", "T");

			if (!doExport) {
				for (int i = 1; ; ++i) {
					file = Environment.newFile("extractionmodel" + File.separator + "by-example").getPath();
					File newFile = new File(file);
					newFile.mkdirs();
					file += File.separator + "SbE-" + (dataModel.getDisplayName(stable).replaceAll("['`\"/\\\\\\~]+", "")) + "-" + ts + (i > 1? "-" + Integer.toString(i) : "") + ".jm";
					newFile = new File(file);
					if (!newFile.exists()) {
						break;
					}
				}
			} else {
				file = Configuration.getInstance().createTempFile().getPath();
			}

			Map<String, Map<String, double[]>> positions = new TreeMap<String, Map<String,double[]>>();
			collectPositions(positions);
			String currentModelSubfolder = DataModelManager.getCurrentModelSubfolder(executionContext);
			dataModel.save(file, stable, new SubjectLimitDefinition(null, null), subjectCondition, ScriptFormat.SQL, restrictionDefinitions, positions, new ArrayList<ExtractionModel.AdditionalSubject>(), currentModelSubfolder);

			final ExtractionModelFrame extractionModelFrame = ExtractionModelFrame.createFrame(file, false, !doExport, null, executionContext);
			extractionModelFrame.setDefaultExportFileName("by-example" + File.separator + (dataModel.getDisplayName(stable).replaceAll("['`\"/\\\\\\~]+", "") + ".sql"));
			Window w = SwingUtilities.getWindowAncestor(this);
			extractionModelFrame.setResultFileLoader(fileName -> {
				if (w == null || !w.isVisible()) {
					return false;
				}
				loadScriptFile(fileName);
				return true;
			});
			extractionModelFrame.setDbConnectionDialogClone(getDbConnectionDialog());
			if (doExport) {
				extractionModelFrame.openExportDialog(false,
					new Runnable() {
						@Override
						public void run() {
							try {
								reloadDataModel();
							} catch (Exception e) {
								throw new RuntimeException(e);
							}
						}
					},
					new Runnable() {
						@Override
						public void run() {
							extractionModelFrame.dispose();
						}
					});
			} else {
				extractionModelFrame.markDirty();
				extractionModelFrame.expandAll();
			}
		} catch (Throwable e) {
			UIUtil.showException(this, "Error", e, session);
		} finally {
			UIUtil.resetWaitCursor(parent);
		}
	}

	private DefaultMutableTreeNode addChildNodes(BrowserContentPane browserContentPane, Collection<Association> restrictedDependencies, int[] count) {
		DefaultMutableTreeNode node = new DefaultMutableTreeNode(dataModel.getDisplayName(browserContentPane.table));
		count[0]++;
		Set<Table> regardedChildren = new HashSet<Table>();
		for (RowBrowser rb: browserContentPane.getChildBrowsers()) {
			DefaultMutableTreeNode childNode = addChildNodes(rb.browserContentPane, restrictedDependencies, count);
			node.add(childNode);
			regardedChildren.add(rb.browserContentPane.table);
		}
		for (final Association dep: restrictedDependencies) {
			if (dep.source == browserContentPane.table && !regardedChildren.contains(dep.destination)) {
				node.add(new DefaultMutableTreeNode(new Object() {
					String item = dataModel.getDisplayName(dep.destination);
					@Override
					public String toString() {
						return item;
					}
				}));
				count[0]++;
			}
		}
		return node;
	}

	private void disableDisregardedNonParentsOfDestination(Association a,
			Collection<Association> regardedAssociations,
			List<RestrictionDefinition> restrictionDefinitions) {
		for (Association npa: a.destination.associations) {
			if (!regardedAssociations.contains(npa)) {
				regardedAssociations.add(npa);
				if (npa.isInsertDestinationBeforeSource()) {
					disableDisregardedNonParentsOfDestination(npa, regardedAssociations, restrictionDefinitions);
				} else {
					RestrictionDefinition rest = new RestrictionDefinition(npa.source, npa.destination, npa.getName(), null, true);
					restrictionDefinitions.add(rest);
				}
			}
		}
	}

	private static class RestrictionLiteral {
		public String condition;
		public int distanceFromRoot;
		public boolean isIgnored;
		public boolean isIgnoredIfReversalIsRestricted = false;
		@Override
		public String toString() {
			return "Cond:" + condition + " Dist: " + distanceFromRoot + " isIgnored: " + isIgnored + " isIgnoredIfReversalIsRestricted: " + isIgnoredIfReversalIsRestricted;
		}
	}

	/**
	 * Creates restriction according to the given {@link Relationship} tree.
	 *
	 * @param root root of tree
	 * @return restrictions
	 */
	private List<RestrictionDefinition> createRestrictions(Relationship root, Table subject, Collection<Association> regardedAssociations, Collection<Association> restrictedDependencies, Collection<RestrictionDefinition> restrictedDependencyDefinitions) {
		List<RestrictionDefinition> restrictionDefinitions = new ArrayList<RestrictionDefinition>();

		Map<Association, List<RestrictionLiteral>> restrictionLiterals = new HashMap<Association, List<RestrictionLiteral>>();
		collectRestrictionLiterals(restrictionLiterals, root, subject, 0);

		for (Association association: restrictionLiterals.keySet()) {
			RestrictionDefinition rest = createRestrictionDefinition(association, restrictionLiterals, true);

			regardedAssociations.add(association);
			if (rest.isIgnored || (rest.condition != null && rest.condition.trim().length() != 0)) {
				restrictionDefinitions.add(rest);
				if (association.isInsertDestinationBeforeSource() && rest.isIgnored) {
					restrictedDependencies.add(association);
					restrictedDependencyDefinitions.add(rest);
				}
			}
		}

		return restrictionDefinitions;
	}

	private RestrictionDefinition createRestrictionDefinition(Association association, Map<Association, List<RestrictionLiteral>> restrictionLiterals, boolean checkReversal) {
		List<RestrictionLiteral> lits = restrictionLiterals.get(association);
		boolean useDistance = false;
		boolean hasTrue = false;
		boolean hasNotTrue = false;
		boolean hasNotFalse = false;
		Integer lastDist = null;
		for (RestrictionLiteral l: lits) {

			if (l.isIgnoredIfReversalIsRestricted) {

				if (checkReversal) {
					RestrictionDefinition revRest = createRestrictionDefinition(association.reversalAssociation, restrictionLiterals, false);
					if (revRest.isIgnored || (revRest.condition != null && revRest.condition.trim().length() > 0)) {
						l.isIgnored = true;
					} else {
						l.isIgnored = false;
						l.condition = null;
					}
					l.isIgnoredIfReversalIsRestricted = false;
				} else {
					l.isIgnored = true;
					l.isIgnoredIfReversalIsRestricted = false;
				}
			}

			// disabled since 5.0

//			if (lastDist != null && lastDist != l.distanceFromRoot) {
//				useDistance = true;
//			}
//			lastDist = l.distanceFromRoot;

			if (!l.isIgnored) {
				hasNotFalse = true;
				if (l.condition == null || l.condition.trim().length() == 0) {
					hasTrue = true;
				} else {
					hasNotTrue = true;
				}
			} else {
				hasNotTrue = true;
			}
		}

		boolean isIgnored;
		String condition = null;

		if (!hasNotFalse) {
			isIgnored = true;
		} else if (!hasNotTrue) {
			isIgnored = false;
		} else if (hasTrue && !useDistance) {
			isIgnored = false;
		} else {
			for (RestrictionLiteral l: lits) {
				if (!l.isIgnored) {
					String c = null;
					if (useDistance) {
						c = l.distanceFromRoot == 0? "A.$IS_SUBJECT" : ("A.$DISTANCE=" + l.distanceFromRoot);
					}
					if (l.condition != null && l.condition.trim().length() > 0) {
						if (c == null) {
							c = l.condition;
						} else {
							c = c + " and (" + l.condition + ")";
						}
					}
					if (condition == null) {
						condition = c;
					} else {
						condition += " or " + c;
					}
				}
			}
			isIgnored = false;
		}
		RestrictionDefinition rest = new RestrictionDefinition(association.source, association.destination, association.getName(), condition, isIgnored);
		return rest;
	}

	/**
	 * Collects restriction literals per association according to a given {@link Relationship} tree.
	 *
	 * @param restrictionLiterals to put literals into
	 * @param root root of tree
	 * @param distanceFromRoot distance
	 */
	private void collectRestrictionLiterals(Map<Association, List<RestrictionLiteral>> restrictionLiterals, Relationship root, Table subject, int distanceFromRoot) {
		for (Association association: subject.associations) {
			List<Relationship> children = new ArrayList<QueryBuilderDialog.Relationship>();
			for (Relationship r: root.children) {
				if (r.association == association) {
					children.add(r);
				}
			}
			if (children.isEmpty()) {
				children.add(null);
			}
			for (Relationship child: children) {
				RestrictionLiteral restrictionLiteral = new RestrictionLiteral();
				restrictionLiteral.distanceFromRoot = distanceFromRoot;
				restrictionLiteral.isIgnored = false;
				if (child == null) {
					restrictionLiteral.isIgnored = true;
//					if (association.isInsertDestinationBeforeSource()) {
						if (root.association != null && association == root.association.reversalAssociation) {
							if (association.getCardinality() == Cardinality.MANY_TO_ONE
									||
								association.getCardinality() == Cardinality.ONE_TO_ONE) {
								restrictionLiteral.isIgnoredIfReversalIsRestricted = true;
							}
						}
//					}
				} else {
					restrictionLiteral.condition = child.whereClause == null? "" : SqlUtil.replaceAliases(child.whereClause, "B", "A");
					collectRestrictionLiterals(restrictionLiterals, child, association.destination, distanceFromRoot + 1);
				}
				List<RestrictionLiteral> literals = restrictionLiterals.get(association);
				if (literals == null) {
					literals = new ArrayList<BrowserContentPane.RestrictionLiteral>();
					restrictionLiterals.put(association, literals);
				}
				literals.add(restrictionLiteral);
			}
		}
	}

	private void openSQLDialog(String titel, int x, int y, Object sql) {
		UIUtil.setWaitCursor(this);
		JDialog d;
		try {
			String LF = System.getProperty("line.separator", "\n");
			String sqlString = sql.toString().trim() + LF;
			if (sqlString.length() > 10L*1024L*1024L) {
				int o = JOptionPane.showOptionDialog(this, "SQL Script is large (" + (sqlString.length() / 1024) + " KB)", "SQL Script is large", JOptionPane.YES_NO_OPTION, JOptionPane.INFORMATION_MESSAGE, null, new Object[] { "Open", "Cancel", "Save Script" }, "Save Script");
				if (o == 2) {
					String fn = UIUtil.choseFile(null, ".", "Save SQL Script", ".sql", this, false, false, false);
					if (fn != null) {
						try {
							PrintWriter out = new PrintWriter(new FileWriter(fn));
							out.print(sqlString);
							out.close();
						} catch (Throwable e) {
							UIUtil.showException(this, "Error saving script", e, UIUtil.EXCEPTION_CONTEXT_USER_ERROR);
						}
					}
				}
				if (o != 0) {
					return;
				}
			}
			d = new JDialog(getOwner(), "Create SQL - " + titel, true);
			d.getContentPane().add(new SQLDMLPanel(sqlString, getSqlConsole(false), session, getMetaDataSource(),
					new Runnable() {
						@Override
						public void run() {
							reloadRows();
						}
					},
					new Runnable() {
						@Override
						public void run() {
							getSqlConsole(true);
						}
					},
					d, executionContext));
			d.pack();
			d.setLocation(x - 50, y - 100);
			d.setSize(800, Math.max(d.getHeight() + 20, 400));
			d.setLocation(getOwner().getX() + (getOwner().getWidth() - d.getWidth()) / 2, Math.max((int) UIUtil.getScreenBounds().getY(), getOwner().getY() + (getOwner().getHeight() - d.getHeight()) / 2));
			UIUtil.fit(d);
		} catch (Throwable e) {
			UIUtil.showException(this, "Error", e);
			return;
		} finally {
			UIUtil.resetWaitCursor(this);
		}
		d.setVisible(true);
	}

	protected abstract SQLConsole getSqlConsole(boolean switchToConsole);

	private void appendClosure() {
		if (getParentBrowser() != null) {
			if (rowsClosure.currentClosureRootPane == this) {
				List<Integer> selectedRows = new ArrayList<Integer>();
				RowSorter<? extends TableModel> rowSorter = rowsTable.getRowSorter();
				for (int i = rows.size() - 1; i >= 0; --i) {
					if (rowsClosure.currentClosureRootID.contains(rows.get(i).nonEmptyRowId)) {
						int vi = rowSorter.convertRowIndexToView(i);
						if (vi >= 0) {
							selectedRows.add(vi);
						}
					}
				}
				resetCurrentRowSelection();
				for (int si: selectedRows) {
					setCurrentRowSelection(si, true, true, true);
				}
				setCurrentRowSelection(-1, true);
			} else {
				BrowserContentPane parentContentPane = getParentBrowser().browserContentPane;

				Set<Pair<BrowserContentPane, Row>> newElements = new HashSet<Pair<BrowserContentPane, Row>>();
				synchronized (getMonitorForFindClosure()) {
					FindClosureContext findClosureContext = new FindClosureContext();
					for (Pair<BrowserContentPane, Row> e: rowsClosure.currentClosure) {
						if (e.a == parentContentPane) {
							parentContentPane.findClosure(e.b, newElements, true, findClosureContext);
						}
					}
				}
				rowsClosure.currentClosure.addAll(newElements);
				rowsClosure.currentClosureRowIDs.clear();
				for (Pair<BrowserContentPane, Row> r: rowsClosure.currentClosure) {
					rowsClosure.currentClosureRowIDs.add(new Pair<BrowserContentPane, String>(r.a, r.b.nonEmptyRowId));
				}
				rowsTable.repaint();
				adjustClosure(null, this);
			}
		}
	}

	protected void setCurrentRowSelectionAndReloadChildrenIfLimitIsExceeded(int i, boolean append) {
		setCurrentRowSelection(i, append);
		if (i >= 0) {
			reloadChildrenIfLimitIsExceeded();
		}
	}

	protected void setCurrentRowSelection(int i, boolean append) {
		setCurrentRowSelection(i, append, false, true);
	}

	protected void setCurrentRowSelection(int i, boolean append, boolean withoutAdjustment, boolean doScroll) {
		currentRowSelection = i;
		if (i >= 0) {
			int mi = rowsTable.getRowSorter().convertRowIndexToModel(i);
			if (mi >= 0 && mi < rows.size()) {
				Row row = rows.get(mi);
				if (!append) {
					for (Pair<BrowserContentPane, Row> e: rowsClosure.currentClosure) {
						e.a.currentRowSelection = -1;
					}
					rowsClosure.currentClosure.clear();
					rowsClosure.parentPath.clear();
					rowsClosure.currentClosureRootID.clear();
				}
				rowsClosure.currentClosureRootID.add(row.nonEmptyRowId);
				rowsClosure.currentClosureRootPane = this;
				findClosure(row);
				if (doScroll) {
					Rectangle visibleRect = rowsTable.getVisibleRect();
					Rectangle pos = rowsTable.getCellRect(i, 0, false);
					rowsTable.scrollRectToVisible(new Rectangle(visibleRect.x, pos.y, 1, pos.height));
				}
			}
		}
		if (!withoutAdjustment) {
			rowsClosure.currentClosureRowIDs.clear();
			for (Pair<BrowserContentPane, Row> r: rowsClosure.currentClosure) {
				rowsClosure.currentClosureRowIDs.add(new Pair<BrowserContentPane, String>(r.a, r.b.nonEmptyRowId));
			}
			rowsTable.repaint();
			adjustClosure(this, null);
		}
	}

	private void resetCurrentRowSelection() {
		currentRowSelection = -1;
		rowsClosure.currentClosure.clear();
		rowsClosure.parentPath.clear();
		rowsClosure.currentClosureRootID.clear();
		rowsTable.repaint();
		adjustClosure(this, null);
	}

	private void reloadChildrenIfLimitIsExceeded() {
		for (RowBrowser ch: getChildBrowsers()) {
			if (ch.browserContentPane != null) {
				if (ch.browserContentPane.isLimitExceeded) {
					Boolean oldForceAdjustRows = Desktop.forceAdjustRows;
					try {
						Desktop.forceAdjustRows = true;
						ch.browserContentPane.reloadRows("because rows limit is exceeded");
					} finally {
						Desktop.forceAdjustRows = oldForceAdjustRows;
					}
				} else {
					ch.browserContentPane.reloadChildrenIfLimitIsExceeded();
				}
			}
		}
	}

	private JPopupMenu createNavigationMenu(JPopupMenu popup, final Row row, final int rowIndex, List<String> assList, Map<String, Association> assMap,
			String title, String prefix, final boolean navigateFromAllRows, final int rowCountPriority, final AllNonEmptyItem allNonEmptyItem, final Object context) {
		JScrollC2Menu nav = new JScrollC2Menu(title);

		if (row != null) {
			// doesn't make much sense to navigate from single rows.
			return popup;
		}

		if (prefix.equals("1")) {
			nav.setIcon(UIUtil.scaleIcon(this, redDotIcon));
		}
		if (prefix.equals("2")) {
			nav.setIcon(UIUtil.scaleIcon(this, greenDotIcon));
		}
		if (prefix.equals("3")) {
			nav.setIcon(UIUtil.scaleIcon(this, blueDotIcon));
		}
		if (prefix.equals("4")) {
			nav.setIcon(UIUtil.scaleIcon(this, greyDotIcon));
		}

		final List<Row> pRows;
		if (row == null) {
			pRows = Collections.emptyList();
		} else {
			pRows = getSelectedRows(row);
		}
		String countCondition = toCondition(pRows);

		int l = 0;
		for (String name : assList) {
			if (!name.startsWith(prefix)) {
				continue;
			}

			final Association association = assMap.get(name);

			++l;

			final JMenuItem item = new JMenuItem("  " + (name.substring(1)) + "   ");
			item.setToolTipText(assocToolTip(association.getUnrestrictedJoinCondition(), association));
			final JLabel countLabel = new JLabel(". >99999 ") {
				@Override
				public void paint(Graphics g) {
					if (!getText().startsWith(".")) {
						super.paint(g);
					}
				}
			};

			boolean excludeFromANEmpty = false;
			for (RowBrowser child: getChildBrowsers()) {
				if (association == child.association &&
						(child.browserContentPane.getAndConditionText().trim().length() == 0
						|| child.browserContentPane.getAndConditionText().trim().equals(countCondition))) {
					item.setFont(item.getFont().deriveFont(item.getFont().getStyle() | Font.ITALIC));
					excludeFromANEmpty = true;
					break;
				}
			}

			if (association.reversalAssociation == this.association) {
				excludeFromANEmpty = true;
			}

			final ActionListener itemAction = new ActionListener() {
				@Override
				public void actionPerformed(ActionEvent e) {
					if (navigateFromAllRows) {
						navigateTo(association, null);
					} else {
						navigateTo(association, pRows);
					}
				}
			};
			item.addActionListener(itemAction);
			if (!excludeFromANEmpty) {
				allNonEmptyItem.todo++;
			}
			final boolean fExcludeFromANEmpty = excludeFromANEmpty;

			if (!isPending && !rows.isEmpty()) {
				getRunnableQueue().add(new RunnableWithPriority() {

					final int MAX_RC = 1000;

					String andConditionText = getAndConditionText();

					@Override
					public int getPriority() {
						return rowCountPriority;
					}

					@Override
					public void run() {
						List<Row> r;
						Pair<String, Association> key;
						if (rowIndex < 0) {
							r = rows;
							key = new Pair<String, Association>("", association);
						} else {
							r = pRows;
							key = new Pair<String, Association>(row.nonEmptyRowId, association);
						}

						Pair<RowCount, Long> cachedCount = rowCountCache.get(key);
						RowCount rowCount;
						if (cachedCount != null && cachedCount.b > System.currentTimeMillis()) {
							rowCount = cachedCount.a;
						} else {
							RowCounter rc = new RowCounter(table, association, r, session, rowIdSupport);
							try {
								rowCount = rc.countRows(andConditionText, context, MAX_RC + 1, false);
							} catch (SQLException e) {
								rowCount = new RowCount(-1, true);
							}
							rowCountCache.put(key, new Pair<RowCount, Long>(rowCount, System.currentTimeMillis() + MAX_ROWCOUNTCACHE_RETENTION_TIME));
						}

						final RowCount count = rowCount;

						UIUtil.invokeLater(new Runnable() {
							@Override
							public void run() {
								String cs = " " + (count.count < 0? "?" : (count.count > MAX_RC)? (">" + MAX_RC) : count.isExact? count.count : (">" + count.count)) + " ";
								countLabel.setText(cs);
								if (count.count == 0) {
									countLabel.setForeground(Colors.Color_192_192_192);
								}
								if (!fExcludeFromANEmpty) {
									allNonEmptyItem.rowsCounted(count.count, cs, itemAction, name.substring(1));
								}
							}
						});
					}
				});
			}

			GridBagConstraints gridBagConstraints = new java.awt.GridBagConstraints();
			gridBagConstraints.gridx = 1;
			gridBagConstraints.gridy = l;
			gridBagConstraints.fill = java.awt.GridBagConstraints.HORIZONTAL;
			gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
			gridBagConstraints.weightx = 1.0;
			nav.getPopupMenu().add(item, gridBagConstraints);
			gridBagConstraints = new java.awt.GridBagConstraints();
			gridBagConstraints.gridx = 2;
			gridBagConstraints.gridy = l;
			gridBagConstraints.fill = java.awt.GridBagConstraints.NONE;
			gridBagConstraints.anchor = java.awt.GridBagConstraints.EAST;
			gridBagConstraints.weightx = 1.0;
			nav.getPopupMenu().add(countLabel, gridBagConstraints);
			
			countLabel.setHorizontalAlignment(SwingConstants.RIGHT);
			countLabel.setForeground(Colors.Color_0_80_200);
		}
		if (l > 0) {
			popup.add(nav);
		}
		return popup;
	}

	private long lastReloadTS = 0;

	/**
	 * Reloads rows.
	 */
	public void reloadRows() {
		reloadRows(null);
	}

	boolean loadedRowsAreRestricted = false;

	/**
	 * Reloads rows.
	 */
	public void reloadRows(String cause) {
		if (!suppressReload && !suppressReloadStatic) {
			lastReloadTS = System.currentTimeMillis();
			cancelLoadJob(true);
			setPendingState(true, true);
			rows.clear();
			cancelPendingLobBackgroundScans();
			resetRowOriginMembership();
			updateMode("loading", cause);
			setPendingState(false, false);
			int limit = getOwnReloadLimit();
			LoadJob reloadJob;
			loadedRowsAreRestricted = false;
			if (statementForReloading != null) {
				reloadJob = new LoadJob(limit, statementForReloading, false);
			} else {
				loadedRowsAreRestricted = !(table instanceof SqlStatementTable) && !getAndConditionText().trim().isEmpty();
				reloadJob = new LoadJob(limit, (table instanceof SqlStatementTable)? "" : getAndConditionText(), selectDistinctCheckBox.isSelected());
				currentSelectedRowCondition = getAndConditionText();
			}
			synchronized (this) {
				currentLoadJob = reloadJob;
			}
			getRunnableQueue().add(reloadJob);
		}
	}

	/**
	 * Reload rows from {@link #table}.
	 *
	 * @param rows
	 *            to put the rows into
	 * @param loadJob
	 *            cancellation context
	 * @param limit
	 *            row number limit
	 */
	private void reloadRows(ResultSet inputResultSet, String andCond, final List<Row> rows, LoadJob loadJob, int limit, boolean selectDistinct) throws SQLException {
		try {
			session.setSilent(true);
			reloadRows(inputResultSet, andCond, rows, loadJob, limit, selectDistinct, null);
			return;
		} catch (Throwable e) { // embedded DBMS may throw non-SQLException
			CancellationHandler.rethrowIfCancelled(e, loadJob);
			Session._log.warn("failed, try another strategy (" + CancellationHandler.describe(e) + ")");
		} finally {
			session.setSilent(false);
		}
		Map<String, Boolean> existingColumnsLowerCase = null;
		if (!(table instanceof SqlStatementTable) && statementForReloading == null) {
			existingColumnsLowerCase = findColumnsLowerCase(table, session);
		}
		reloadRows(inputResultSet, andCond, rows, loadJob, limit, selectDistinct, existingColumnsLowerCase);
	}

	/**
	 * Finds the columns of a given {@link Table}.
	 *
	 * @param table the table
	 * @param session the statement executor for executing SQL-statements
	 */
	private Map<String, Boolean> findColumnsLowerCase(Table table, Session session) {
		try {
			Map<String, Boolean> columns = new HashMap<String, Boolean>();
			Quoting quoting = Quoting.getQuoting(session);
			String defaultSchema = JDBCMetaDataBasedModelElementFinder.getDefaultSchema(session, session.getSchema());
			String schema = quoting.unquote(table.getOriginalSchema(defaultSchema));
			String tableName = quoting.unquote(table.getUnqualifiedName());
			ResultSet resultSet = JDBCMetaDataBasedModelElementFinder.getColumns(session, schema, tableName, "%", false, false, null);
			while (resultSet.next()) {
//						1.TABLE_CAT String => table catalog (may be null)
//						2.TABLE_SCHEM String => table schema (may be null)
//						3.TABLE_NAME String => table name
//						4.COLUMN_NAME String => column name
				if (!Quoting.equalsWROSearchPattern(schema, resultSet.getString(1), resultSet.getString(2))) {
					continue;
				}
				if (!Quoting.equalsWROSearchPattern(tableName, resultSet.getString(3))) {
					continue;
				}
				String colName = resultSet.getString(4);
				if (quoting.hasCorrectCase(colName)) {
					columns.put(colName.toLowerCase(Locale.ENGLISH), true);
				} else {
					columns.put(colName, false);
				}
			}
			resultSet.close();
			if (columns.isEmpty()) {
				if (session.getMetaData().storesUpperCaseIdentifiers()) {
					schema = schema.toUpperCase(Locale.ENGLISH);
					tableName = tableName.toUpperCase(Locale.ENGLISH);
				} else {
					schema = schema.toLowerCase(Locale.ENGLISH);
					tableName = tableName.toLowerCase(Locale.ENGLISH);
				}
				resultSet = JDBCMetaDataBasedModelElementFinder.getColumns(session, schema, tableName, "%", false, false, null);
				while (resultSet.next()) {
					if (!Quoting.equalsWROSearchPattern(schema, resultSet.getString(1), resultSet.getString(2))) {
						continue;
					}
					if (!Quoting.equalsWROSearchPattern(tableName, resultSet.getString(3))) {
						continue;
					}
					String colName = resultSet.getString(4);
					if (quoting.hasCorrectCase(colName)) {
						columns.put(colName.toLowerCase(Locale.ENGLISH), true);
					} else {
						columns.put(colName, false);
					}
				}
			}
			if (columns.isEmpty()) {
				return null;
			}
			return columns;
		} catch (Exception e) {
			return null;
		}
	}

	/**
	 * Reload rows from {@link #table}.
	 *
	 * @param rows
	 *            to put the rows into
	 * @param loadJob
	 *            cancellation context
	 * @param limit
	 *            row number limit
	 */
	private void reloadRows(ResultSet inputResultSet, String andCond, final List<Row> rows, LoadJob loadJob, int limit, boolean selectDistinct, Map<String, Boolean> existingColumnsLowerCase) throws SQLException {
		if (table instanceof SqlStatementTable || statementForReloading != null) {
			try {
				session.setSilent(true);
				Map<String, List<Row>> rowsMap = new HashMap<String, List<Row>>();
				reloadRows(inputResultSet, null, andCond, null, rowsMap, loadJob, limit, false, null, existingColumnsLowerCase);
				if (rowsMap.get("") != null) {
					rows.addAll(rowsMap.get(""));
				}
			} finally {
				session.setSilent(false);
			}
			return;
		}

		List<Row> pRows = parentRows;
		if (pRows == null) {
			pRows = Collections.singletonList(null);
		} else {
			pRows = new ArrayList<Row>(pRows);
		}
		Map<String, Row> rowSet = new HashMap<String, Row>();
		loadJob.checkCancellation();
		if (parentRows != null) {
			beforeReload();
		}
		noNonDistinctRows = 0;
		noDistinctRows = 0;

		if (association != null && rowIdSupport.getPrimaryKey(association.source, session).getColumns().isEmpty()) {
			loadRowBlocks(inputResultSet, null, andCond, rows, loadJob, limit, selectDistinct, pRows, rowSet, 1, existingColumnsLowerCase);
		} else {
			if (useInlineViewForResolvingAssociation(session)) {
				try {
					InlineViewStyle inlineViewStyle = session.getInlineViewStyle();
					if (inlineViewStyle != null) {
						loadRowBlocks(inputResultSet, inlineViewStyle, andCond, rows, loadJob, limit, selectDistinct, pRows, rowSet, 510, existingColumnsLowerCase);
						return;
					}
				} catch (Throwable e) { // embedded DBMS may throw non-SQLException
					CancellationHandler.rethrowIfCancelled(e, loadJob);
					Session._log.warn("failed, try another blocking-size (" + CancellationHandler.describe(e) + ")");
				}
			}
			try {
				loadRowBlocks(inputResultSet, null, andCond, rows, loadJob, limit, selectDistinct, pRows, rowSet, 510, existingColumnsLowerCase);
				return;
			} catch (Throwable e) { // embedded DBMS may throw non-SQLException
				CancellationHandler.rethrowIfCancelled(e, loadJob);
				Session._log.warn("failed, try another blocking-size (" + CancellationHandler.describe(e) + ")");
			}
			try {
				loadRowBlocks(inputResultSet, null, andCond, rows, loadJob, limit, selectDistinct, pRows, rowSet, 300, existingColumnsLowerCase);
				return;
			} catch (Throwable e) { // embedded DBMS may throw non-SQLException
				CancellationHandler.rethrowIfCancelled(e, loadJob);
				Session._log.warn("failed, try another blocking-size (" + CancellationHandler.describe(e) + ")");
			}
			try {
				loadRowBlocks(inputResultSet, null, andCond, rows, loadJob, limit, selectDistinct, pRows, rowSet, 100, existingColumnsLowerCase);
				return;
			} catch (Throwable e) { // embedded DBMS may throw non-SQLException
				CancellationHandler.rethrowIfCancelled(e, loadJob);
				Session._log.warn("failed, try another blocking-size (" + CancellationHandler.describe(e) + ")");
			}
			try {
				loadRowBlocks(inputResultSet, null, andCond, rows, loadJob, limit, selectDistinct, pRows, rowSet, 40, existingColumnsLowerCase);
				return;
			} catch (Throwable e) { // embedded DBMS may throw non-SQLException
				CancellationHandler.rethrowIfCancelled(e, loadJob);
				Session._log.warn("failed, try another blocking-size (" + CancellationHandler.describe(e) + ")");
			}
		}

		loadRowBlocks(inputResultSet, null, andCond, rows, loadJob, limit, selectDistinct, pRows, rowSet, 1, existingColumnsLowerCase);
	}

	static boolean useInlineViewForResolvingAssociation(Session session) {
		return session.dbms.isUseInlineViewsInDataBrowser();
	}

	private void loadRowBlocks(ResultSet inputResultSet, InlineViewStyle inlineViewStyle, String andCond, final List<Row> rows, LoadJob loadJob, int limit, boolean selectDistinct, List<Row> pRows,
			Map<String, Row> rowSet, int NUM_PARENTS, Map<String, Boolean> existingColumnsLowerCase) throws SQLException {
		List<List<Row>> parentBlocks = new ArrayList<List<Row>>();
		List<Row> currentBlock = new ArrayList<Row>();
		Set<String> regPRows = new HashSet<String>();
		Map<Row, Integer> parentRowIndex = new IdentityHashMap<Row, Integer>();
		for (int i = 0; i < pRows.size(); ++i) {
			parentRowIndex.put(pRows.get(i), i);
		}
		parentBlocks.add(currentBlock);
		BrowserContentPane parentPane = null;
		if (getParentBrowser() != null) {
			parentPane = getParentBrowser().browserContentPane;
		}
		for (boolean inClosure: new boolean[] { true, false }) {
			boolean firstNonClosure = false;
			for (Row pRow : pRows) {
				if (parentPane != null) {
					if (rowsClosure.currentClosure.contains(new Pair<BrowserContentPane, Row>(parentPane, pRow))) {
						if (!inClosure) {
							continue;
						}
					} else {
						if (inClosure) {
							continue;
						}
					}
				} else if (!inClosure) {
					break;
				}
				if (currentBlock.size() >= NUM_PARENTS || (!inClosure && !firstNonClosure)) {
					if (!currentBlock.isEmpty()) {
						currentBlock = new ArrayList<Row>();
						parentBlocks.add(currentBlock);
					}
					if (!inClosure) {
						firstNonClosure = true;
					}
				}
				currentBlock.add(pRow);
			}
		}
		int parentIndex = 0;

		if (!pRows.isEmpty()) for (List<Row> pRowBlockI : parentBlocks) {
			List<Row> pRowBlock = pRowBlockI;
			Map<String, List<Row>> newBlockRows = new HashMap<String, List<Row>>();
			boolean loaded = false;

			if (pRowBlock.size() == 1 && pRowBlock.get(0) == null) {
				pRowBlock = null;
			}

			if (session.dbms.getSqlLimitSuffix() != null) {
				try {
					session.setSilent(true);
					reloadRows(inputResultSet, inlineViewStyle, andCond, pRowBlock, newBlockRows, loadJob, limit, false, session.dbms.getSqlLimitSuffix(), existingColumnsLowerCase);
					loaded = true;
				} catch (Throwable e) { // embedded DBMS may throw non-SQLException
					CancellationHandler.rethrowIfCancelled(e, loadJob);
					Session._log.warn("failed, try another limit-strategy (" + CancellationHandler.describe(e) + ")");
				} finally {
					session.setSilent(false);
				}
			}
			if (!loaded) {
				try {
					session.setSilent(true);
					reloadRows(inputResultSet, inlineViewStyle, andCond, pRowBlock, newBlockRows, loadJob, limit, true, null, existingColumnsLowerCase);
					loaded = true;
				} catch (Throwable e) { // embedded DBMS may throw non-SQLException
					CancellationHandler.rethrowIfCancelled(e, loadJob);
					Session._log.warn("failed, try another limit-strategy (" + CancellationHandler.describe(e) + ")");
				} finally {
					session.setSilent(false);
				}
				if (!loaded) {
					try {
						session.setSilent(true);
						reloadRows(inputResultSet, inlineViewStyle, andCond, pRowBlock, newBlockRows, loadJob, limit, false, null, existingColumnsLowerCase);
					} finally {
						session.setSilent(false);
					}
				}
			}
			if (pRowBlock == null) {
				pRowBlock = new ArrayList<Row>();
				pRowBlock.add(null);
			}
			for (Row pRow: pRowBlock) {
				loadJob.checkCancellation();
				boolean dupParent = false;
				if (pRow != null) {
					if (regPRows.contains(pRow.nonEmptyRowId)) {
						dupParent = true;
					}
					regPRows.add(pRow.nonEmptyRowId);
				}
				List<Row> newRows = new ArrayList<Row>();
				String rId = pRow == null? "" : pRow.nonEmptyRowId;
				if (newBlockRows.get(rId) != null) {
					newRows.addAll(newBlockRows.get(rId));
				}
				sortNewRows(newRows);
				if (parentRows != null) {
					if (!newRows.isEmpty()) {
						Integer i = parentRowIndex.get(pRow);
						for (Row r: newRows) {
							r.setParentModelIndex(i != null? i : parentIndex);
						}
					}
					++parentIndex;
					for (Row row : newRows) {
						Row exRow = rowSet.get(row.nonEmptyRowId);
						if (!dupParent) {
							if (exRow != null) {
								++noNonDistinctRows;
							} else {
								++noDistinctRows;
							}
						}
						if (exRow != null && (selectDistinct || dupParent)) {
							addRowToRowLink(pRow, exRow);
						} else {
							rows.add(row);
							addRowToRowLink(pRow, row);
							rowSet.put(row.nonEmptyRowId, row);
							--limit;
						}
					}
				} else {
					rows.addAll(newRows);
					limit -= newRows.size();
				}
				if (limit <= 0) {
					if (parentPane != null) {
						if (rowsClosure.currentClosure.contains(new Pair<BrowserContentPane, Row>(parentPane, pRow))) {
							loadJob.closureLimitExceeded = true;
						}
					}
					break;
				}
			}
			if (limit <= 0) {
				break;
			}
		}
	}

	private void sortNewRows(List<Row> newRows) {
		if (rowsTable != null && rowsTable.getRowSorter() != null) {
			List<? extends SortKey> sk = rowsTable.getRowSorter().getSortKeys();
			final int col;
			final boolean asc;
			if (!sk.isEmpty()) {
				col = sk.get(0).getColumn();
				asc = sk.get(0).getSortOrder() == SortOrder.ASCENDING;
			} else {
				col = getDefaultSortColumn();
				asc = true;
			}
			if (col >= 0) {
				Collections.sort(newRows, new Comparator<Row>() {
					@Override
					public int compare(Row a, Row b) {
						Object va = null;
						if (a != null && a.values != null && a.values.length > col) {
							va = a.values[col];
						}
						if (va instanceof PObjectWrapper) {
							va = ((PObjectWrapper) va).getValue();
						}
						Object vb = null;
						if (b != null && b.values != null && b.values.length > col) {
							vb = b.values[col];
						}
						if (vb instanceof PObjectWrapper) {
							vb = ((PObjectWrapper) vb).getValue();
						}
						if (va == null && vb == null) {
							return 0;
						}
						if (va == null) {
							return -1;
						}
						if (vb == null) {
							return 1;
						}
						if (va.getClass().equals(vb.getClass())) {
							if (va instanceof Comparable<?>) {
								int cmp = ((Comparable<Object>) va).compareTo(vb);
								return asc? cmp : -cmp;
							}
							return 0;
						}
						int cmp = va.getClass().getName().compareTo(vb.getClass().getName());
						return asc? cmp : -cmp;
					}
				});
			}
		}
	}

	/**
	 * Reload rows from {@link #table}.
	 *
	 * @param rows
	 *            to put the rows into
	 */
	private void reloadRows(ResultSet inputResultSet, InlineViewStyle inlineViewStyle, String andCond, final List<Row> parentRows, final Map<String, List<Row>> rows, LoadJob loadJob, int limit, boolean useOLAPLimitation,
			String sqlLimitSuffix, Map<String, Boolean> existingColumnsLowerCase) throws SQLException {
		reloadRows0(inputResultSet, inlineViewStyle, andCond, parentRows, rows, loadJob, parentRows == null? limit : Math.max(5000, limit), useOLAPLimitation, sqlLimitSuffix, existingColumnsLowerCase);
	}

	/**
	 * Gets qualified table name.
	 *
	 * @param t the table
	 * @return qualified name of t
	 */
	static String qualifiedTableName(Table t, Quoting quoting) {
		String schema = t.getSchema("");
		if (schema.length() == 0) {
			return quoting.requote(t.getUnqualifiedName());
		}
		return quoting.requote(schema) + "." + quoting.requote(t.getUnqualifiedName());
	}

	/**
	 * Gets the context for a row origin analysis of a given row, if that question can be
	 * answered at all: an export which keeps the collected rows must have run against the
	 * database this browser is connected to, the row must have a key, and its table must be one
	 * of the data model of that run.
	 *
	 * @param row the row, or <code>null</code>
	 * @return the context, or <code>null</code> if the origin of that row cannot be analyzed
	 */
	/**
	 * Which rows of this browser are part of the subset of the run which keeps its collected rows.
	 */
	private final RowOriginMembership rowOriginMembership = new RowOriginMembership(new RowOriginMembership.Host() {
		@Override
		public RowOriginContext rowOriginContextForTable() {
			return BrowserContentPane.this.rowOriginContextForTable();
		}
		@Override
		public String getTableName() {
			return table.getName();
		}
		@Override
		public void membershipChanged() {
			rowsTable.repaint();
			// the single row view is shown instead of the rows table, so it
			// has to be told as well
			if (singleRowDetailsView != null) {
				singleRowDetailsView.repaint();
			}
			updateRowInSubsetLabel();
		}
		@Override
		public Component getComponent() {
			return BrowserContentPane.this;
		}
	});

	/**
	 * Opens the views which show how rows of this browser have found their way into the subset.
	 */
	private final RowOriginOpener rowOriginOpener = new RowOriginOpener(new RowOriginOpener.Host() {
		@Override
		public JFrame getOwner() {
			return BrowserContentPane.this.getOwner();
		}
		@Override
		public Component getComponent() {
			return BrowserContentPane.this;
		}
		@Override
		public String getTableName() {
			return table.getName();
		}
		@Override
		public String getDisplayName() {
			return dataModel.getDisplayName(table);
		}
		@Override
		public Session getSession() {
			return session;
		}
		@Override
		public void openRowOriginPaths(List<List<RowOriginPath.Step>> paths) {
			BrowserContentPane.this.openRowOriginPaths(paths);
		}
	});

	/**
	 * Width of the marker at the left edge of a row which is part of the subset. Also used by the
	 * single row view, see {@link net.sf.jailer.ui.databrowser.sqlconsole.ColumnsTable#isInSubset()}.
	 */
	public static final int ROW_ORIGIN_MARKER_WIDTH = 4;

	/**
	 * Gets the context whose collected rows the marks refer to, dropping the verdicts of a
	 * previous run. Called from both the rows table and the single row view, since only one of
	 * the two is painted at a time.
	 *
	 * @return the context, or <code>null</code> if nothing is marked here
	 */
	private RowOriginContext currentRowOriginContext() {
		return rowOriginMembership.currentRowOriginContext();
	}

	/**
	 * Whether the row shown in the single row view is part of the subset of the run which keeps
	 * its collected rows. Asks in the background if the verdict is not known yet.
	 *
	 * @return <code>true</code> if the row is known to be part of the subset
	 */
	private boolean isSingleRowInSubset() {
		// same condition as the one which brings the single row view up, see updateTableModel
		if (rows.size() != 1 || noSingleRowDetailsView || currentRowOriginContext() == null) {
			return false;
		}
		Row row = rows.get(0);
		Boolean isMember = rowOriginMembership.getVerdict(row);
		if (isMember == null) {
			requestRowOriginMembership(row);
			return false;
		}
		return isMember;
	}

	/**
	 * Whether the row shown in the single row view is a subject row, the starting point of the
	 * collection. Only meaningful together with {@link #isSingleRowInSubset()}.
	 *
	 * @return <code>true</code> if the row is known to be a subject row
	 */
	private boolean isSingleRowSubject() {
		if (rows.size() != 1 || noSingleRowDetailsView || currentRowOriginContext() == null) {
			return false;
		}
		return rowOriginMembership.isSubject(rows.get(0));
	}

	/**
	 * Whether it is already known that a row is not part of the subset of the run which keeps its
	 * collected rows.
	 * <p>
	 * Only a verdict which has already been read for the marker at the left edge counts. A row
	 * which has not been checked yet is not "known not to be in the subset", so the question stays
	 * open and the menu items stay enabled. Nothing is asked here: a popup has to be built at once,
	 * and an answer arriving later would come too late anyway.
	 *
	 * @param row the row
	 * @return <code>true</code> if the row is known not to belong to the subset
	 */
	private boolean isKnownNotInSubset(Row row) {
		return rowOriginMembership.isKnownNotInSubset(row);
	}

	/**
	 * Whether it is already known that a row is a subject row, that is: the starting point of the
	 * collection rather than something collected through an association.
	 * <p>
	 * There is no path to open for such a row - the chain consists of the row itself. As with
	 * {@link #isKnownNotInSubset(Row)} only a verdict already read for the marker counts.
	 *
	 * @param row the row
	 * @return <code>true</code> if the row is known to be a subject row
	 */
	private boolean isKnownSubjectRow(Row row) {
		return rowOriginMembership.isKnownSubjectRow(row);
	}

	/**
	 * Creates the hint of the single row view and puts it into the header, right of
	 * " Single Row Details ".
	 * <p>
	 * The header ({@code jPanel11}) and its label are generated by the form editor, so the hint is
	 * added here instead of in {@link #initComponents()}, which would lose it on the next round
	 * through the designer. The header belongs to {@code singleRowViewScrollPaneContainer} and is
	 * therefore shown by both kinds of single row view.
	 */
	private void createRowInSubsetLabel() {
		rowInSubsetLabel = new JLabel(ROW_IN_SUBSET_LABEL);
		rowInSubsetLabel.setForeground(Colors.opaque(Colors.rowInSubsetMarkerColor));
		rowInSubsetLabel.setToolTipText(ROW_IN_SUBSET_LABEL_TOOLTIP);
		rowInSubsetLabel.setVisible(false);
		java.awt.GridBagConstraints gridBagConstraints = new java.awt.GridBagConstraints();
		gridBagConstraints.gridx = 2;
		gridBagConstraints.gridy = 0;
		gridBagConstraints.fill = java.awt.GridBagConstraints.VERTICAL;
		gridBagConstraints.anchor = java.awt.GridBagConstraints.SOUTHWEST;
		gridBagConstraints.insets = new java.awt.Insets(2, 2, 0, 2);
		jPanel11.add(rowInSubsetLabel, gridBagConstraints);
	}

	/**
	 * Shows or hides the hint which says that the row of the single row view is part of the
	 * subset. The marker at the left edge alone is easy to miss when there is only one row.
	 */
	private void updateRowInSubsetLabel() {
		if (rowInSubsetLabel == null) {
			return;
		}
		boolean inSubset = isSingleRowInSubset();
		boolean subject = inSubset && isSingleRowSubject();
		String text = subject? ROW_IS_SUBJECT_LABEL : ROW_IN_SUBSET_LABEL;
		// the text can change while the hint stays visible, and with it its width, so it belongs
		// in the condition just as much as the visibility
		if (inSubset != rowInSubsetLabel.isVisible() || !text.equals(rowInSubsetLabel.getText())) {
			rowInSubsetLabel.setText(text);
			rowInSubsetLabel.setForeground(Colors.opaque(subject? Colors.rowIsSubjectMarkerColor : Colors.rowInSubsetMarkerColor));
			rowInSubsetLabel.setToolTipText(subject? ROW_IS_SUBJECT_LABEL_TOOLTIP : ROW_IN_SUBSET_LABEL_TOOLTIP);
			rowInSubsetLabel.setVisible(inSubset);
			// GridBagLayout gives an invisible component no space, so the header has to be
			// laid out anew when the hint appears, goes or changes its wording
			jPanel11.revalidate();
			jPanel11.repaint();
		}
	}

	/**
	 * Notes that a row has become visible and its membership is not known yet.
	 *
	 * @param row the row
	 */
	private void requestRowOriginMembership(Row row) {
		rowOriginMembership.requestRowOriginMembership(row);
	}

	/**
	 * Forgets all verdicts and stops the scans which are still on their way. The rows they refer
	 * to are gone, or they belong to another run.
	 */
	void resetRowOriginMembership() {
		rowOriginMembership.resetRowOriginMembership();
	}

	private static final String ROW_ORIGIN_TITLE = "Why is this Row in the Subset?";
	private static final String ROW_ORIGIN_TOOLTIP = "Shows how this row has found its way into the subset of the last export: through which associations, and starting from which subject row.";
	private static final String ROW_ORIGIN_NO_ROW_TOOLTIP = "Select a single row to see how it has found its way into the subset of the last export.";

	static final String ROW_ORIGIN_PATH_TITLE = "Open Path to Subject";
	private static final String ROW_ORIGIN_PATH_TOOLTIP = "Opens the way of this row into the subset as a chain of table browsers: one per step, from the subject down to this row, each showing the single row it has been collected through.";
	private static final String ROW_ORIGIN_PATH_NO_ROW_TOOLTIP = "Select one or more rows to open their way into the subset as a chain of table browsers.";
	private static final String ROW_ORIGIN_PATH_ROWS_TOOLTIP_1 = "Opens the ways of the ";
	private static final String ROW_ORIGIN_PATH_ROWS_TOOLTIP_2 = " selected rows into the subset as chains of table browsers: one browser per step. Where the rows have taken the same way they share one chain, whose browsers then show them all.";

	private static final String ROW_ORIGIN_NOT_IN_SUBSET_TOOLTIP = "This row is not part of the subset of the last export.";

	private static final String ROW_ORIGIN_PATH_SUBJECT_TOOLTIP = "This row is a subject row: it is the starting point of the collection, so there is no path to open.";

	private static final String ROW_IN_SUBSET_LABEL = "Part of Subset ";
	private static final String ROW_IS_SUBJECT_LABEL = "Subject Row ";
	private static final String ROW_IN_SUBSET_LABEL_TOOLTIP = "This row is part of the subset of the last export.";
	private static final String ROW_IS_SUBJECT_LABEL_TOOLTIP = "This row is a subject row: the collection of the subset has started from it.";

	private RowOriginContext rowOriginContextFor(Row row) {
		if (row == null || row.rowId.length() == 0) {
			return null;
		}
		return rowOriginContextForTable();
	}

	/**
	 * The part of {@link #rowOriginContextFor(Row)} which does not depend on a row: whether the
	 * table of this browser belongs to a run which has kept its collected rows.
	 *
	 * @return the context, or <code>null</code> if nothing can be analyzed here
	 */
	private RowOriginContext rowOriginContextForTable() {
		if (resultSetType != null || table instanceof SqlStatementTable) {
			return null;
		}
		if (session == null || session.dbUrl == null || table.getName() == null) {
			return null;
		}
		RowOriginContext context = RetainedEntityGraphs.getCurrentFor(session.dbUrl);
		if (context == null) {
			return null;
		}
		Table originTable = context.getDataModel().getTable(table.getName());
		if (originTable == null || context.getRowIdSupport().getPrimaryKey(originTable).getColumns().isEmpty()) {
			return null;
		}
		return context;
	}

	/**
	 * Gets the row a row related action of the browser wide menu works on.
	 * <p>
	 * Holds a browser a single row, that one is meant, selected or not: there is nothing else it
	 * could be. That is not a rare case but the usual one for these actions - the single row view
	 * shows no row table to select in at all, and every browser of a row origin path holds exactly
	 * one row. Without it the buttons of the bar next to a table browser would be disabled in just
	 * those places where they are wanted most.
	 *
	 * @return the only row, or the selected one if exactly one is selected, else <code>null</code>
	 */
	private Row singleSelectedRow() {
		if (rows == null) {
			return null;
		}
		if (rows.size() == 1) {
			return rows.get(0);
		}
		if (rowsTable == null || rowsTable.getSelectedRowCount() != 1) {
			return null;
		}
		int i = rowsTable.getSelectedRow();
		if (i < 0) {
			return null;
		}
		if (rowsTable.getRowSorter() != null) {
			i = rowsTable.getRowSorter().convertRowIndexToModel(i);
		}
		return i >= 0 && i < rows.size()? rows.get(i) : null;
	}

	/**
	 * Gets the rows a way to a subject is to be laid out for, asked from the table itself: that
	 * menu belongs to the table browser, not to a row.
	 * <p>
	 * The same reading {@link #singleSelectedRow()} has - the only row of the browser, or what is
	 * selected - only that several selected rows are an answer here rather than none.
	 *
	 * @return the rows, possibly empty
	 */
	private List<Row> rowsForOriginPath() {
		List<Row> result = new ArrayList<Row>();
		if (rows == null) {
			return result;
		}
		if (rows.size() == 1) {
			result.add(rows.get(0));
			return result;
		}
		if (rowsTable == null) {
			return result;
		}
		try {
			for (int si: rowsTable.getSelectedRows()) {
				int i = rowsTable.getRowSorter() != null? rowsTable.getRowSorter().convertRowIndexToModel(si) : si;
				if (i >= 0 && i < rows.size()) {
					result.add(rows.get(i));
				}
			}
		} catch (Exception e) {
			LogUtil.warn(e);
		}
		return result;
	}

	/**
	 * Opens the window which shows how a row has found its way into the subset.
	 *
	 * @param row the row
	 * @param context the context of the run which has kept the collected rows
	 */
	private void openRowOrigin(final Row row, final RowOriginContext context) {
		rowOriginOpener.openRowOrigin(row, context);
	}

	/**
	 * Whether the rows have been cut by the row limit.
	 */
	public boolean isRowLimitExceeded() {
		return isLimitExceeded;
	}

	/**
	 * Gets the indexes of the columns known to belong to a primary key.
	 */
	public Set<Integer> getPrimaryKeyColumnIndexes() {
		Set<Integer> result = new TreeSet<Integer>(pkColumns);
		result.addAll(pkColumnsConsole);
		return result;
	}

	/**
	 * Gets the indexes of the columns known to belong to a foreign key.
	 */
	public Set<Integer> getForeignKeyColumnIndexes() {
		Set<Integer> result = new TreeSet<Integer>(fkColumns);
		result.addAll(fkColumnsConsole);
		return result;
	}

	/**
	 * Gets the columns of the rows' values and the primary key of the table of the data model the rows belong to.
	 *
	 * @param columnsOut receives the columns of the rows' values
	 * @param pkIndexesOut receives the indexes of the primary key columns in <code>columnsOut</code>
	 * @return <code>null</code>, or the reason why the rows can't be identified by the primary key of a table
	 */
	private String tablePrimaryKey(List<Column> columnsOut, List<Integer> pkIndexesOut) {
		if (table == null || table instanceof SqlStatementTable) {
			return "Only available for rows of a table of the data model.";
		}
		PrimaryKey pk = rowIdSupport.getPrimaryKey(table, session, true);
		List<Column> columns = rowIdSupport.getColumns(table, session, true);
		columnsOut.addAll(columns);
		if (pk == null || pk.getColumns().isEmpty()) {
			return "The table has no primary key.";
		}
		for (Column pkColumn: pk.getColumns()) {
			int i = -1;
			for (int ci = 0; ci < columns.size(); ++ci) {
				if (Quoting.equalsIgnoreQuotingAndCase(columns.get(ci).name, pkColumn.name)) {
					i = ci;
					break;
				}
			}
			if (i < 0 || rowIdSupport.isRowIdColumn(pkColumn)) {
				return "The table has no primary key.";
			}
			pkIndexesOut.add(i);
		}
		return null;
	}

	/**
	 * Creates the handler that makes rows of the table equal to other ones (see {@link CompareDialog}),
	 * executed in the session of this browser.
	 *
	 * @param reloadAfterExecution whether to reload the rows after the script has been executed
	 * @return the handler, or <code>null</code> if the rows don't belong to a table of the data model with primary key
	 */
	public CompareDialog.SyncHandler createSyncHandler(boolean reloadAfterExecution) {
		return createSyncHandler(reloadAfterExecution, null);
	}

	/**
	 * Creates the handler that makes rows of the table equal to other ones (see {@link CompareDialog}),
	 * executed in the session of this browser.
	 *
	 * @param reloadAfterExecution whether to reload the rows after the script has been executed
	 * @param sourceColumns names of the table's columns of the other rows (the left side), used for a column this browser knows no name of, or <code>null</code>
	 * @return the handler, or <code>null</code> if the rows don't belong to a table of the data model with primary key
	 */
	public CompareDialog.SyncHandler createSyncHandler(boolean reloadAfterExecution, List<String> sourceColumns) {
		return createSyncHandler(reloadAfterExecution, sourceColumns, false);
	}

	/**
	 * Creates the handler that makes rows of the table equal to other ones (see {@link CompareDialog}),
	 * executed in the session of this browser.
	 *
	 * @param reloadAfterExecution whether to reload the rows after the script has been executed
	 * @param sourceColumns names of the table's columns of the other rows (the left side), used for a column this browser knows no name of, or <code>null</code>
	 * @param namesAsRead whether the rows to change (the right side) are not these rows but have been read from the table, with its column names
	 * @return the handler, or <code>null</code> if the rows don't belong to a table of the data model with primary key
	 */
	public CompareDialog.SyncHandler createSyncHandler(boolean reloadAfterExecution, List<String> sourceColumns, boolean namesAsRead) {
		List<String> targetColumns = syncTargetColumns();
		if (targetColumns == null) {
			return null;
		}
		return CompareWithConnection.syncHandler(session, CompareWithConnection.tableName(table), namesAsRead? null : targetColumns, sourceColumns,
				getSqlConsole(false), getMetaDataSource(), () -> getSqlConsole(true), reloadAfterExecution? this::reloadRows : null, executionContext);
	}

	/**
	 * Creates the handler that creates a script that repeats the changes made since these rows have been read
	 * (see {@link CompareWithConnection#replayHandler(Session, String, List, SQLConsole, MetaDataSource, Runnable, ExecutionContext, String)}).
	 *
	 * @param note additional comment in the head of the script, or <code>null</code>
	 * @return the handler, or <code>null</code> if the rows don't belong to a table of the data model with primary key
	 */
	public CompareDialog.SyncHandler createReplayHandler(String note) {
		List<String> targetColumns = syncTargetColumns();
		if (targetColumns == null) {
			return null;
		}
		return CompareWithConnection.replayHandler(session, CompareWithConnection.tableName(table), targetColumns,
				getSqlConsole(false), getMetaDataSource(), () -> getSqlConsole(true), executionContext, note);
	}

	/**
	 * Gets the name in the table per column of the rows, <code>null</code> for a column that is none of the table's
	 * (an expression of a result of the SQL Console, a virtual column).
	 *
	 * @return the names, or <code>null</code> if the rows don't belong to a table of the data model with primary key
	 */
	public List<String> syncTargetColumns() {
		List<Column> columns = new ArrayList<Column>();
		if (tablePrimaryKey(columns, new ArrayList<Integer>()) != null || columns.size() != rowsTable.getModel().getColumnCount()) {
			return null;
		}
		List<String> targetColumns = new ArrayList<String>();
		for (Column column: columns) {
			targetColumns.add(column.name == null || column.isVirtual()? null : column.name);
		}
		return targetColumns;
	}

	/**
	 * Adds the submenu "Compare" (with each other, with the current data, with another result, with a connection) to the row context menu.
	 *
	 * @param popup the menu
	 * @param index insert position
	 * @param row the row the menu is opened for
	 * @param selectedRowsIndexes model indexes of the selected rows
	 * @return the added items
	 */
	private List<JMenuItem> addCompareMenuItems(JPopupMenu popup, int index, Row row, Set<Integer> selectedRowsIndexes) {
		JMenu compareMenu = new JMenu("Compare");
		compareMenu.setIcon(compareIcon);
		final List<Row> selectedRows = new ArrayList<Row>();
		if (selectedRowsIndexes != null) {
			for (Integer si: selectedRowsIndexes) {
				if (si >= 0 && si < rows.size()) {
					selectedRows.add(rows.get(si));
				}
			}
		}
		if (selectedRows.isEmpty() && row != null) {
			selectedRows.add(row);
		}
		List<String> columnNames = new ArrayList<String>();
		for (int i = 0; i < rowsTable.getModel().getColumnCount(); ++i) {
			columnNames.add(rowsTable.getModel().getColumnName(i));
		}
		BiFunction<Integer, Object, String> display = (column, value) -> browserContentCellEditor.cellContentToText(column, value);

		Supplier<CompareDialog.SyncHandler> sync = () -> createSyncHandler(true);

		JMenuItem compareRows = new JMenuItem("Compare with Each Other");
		compareRows.setToolTipText(selectedRows.size() == 2? "Compares the two selected rows with each other, column by column."
				: "Select exactly two rows to compare them with each other (" + (selectedRows.size() == 1? "one row is" : selectedRows.size() + " rows are") + " selected).");
		compareRows.setEnabled(selectedRows.size() == 2);
		compareRows.addActionListener(e -> {
			String title0 = "Row " + (rows.indexOf(selectedRows.get(0)) + 1);
			String title1 = "Row " + (rows.indexOf(selectedRows.get(1)) + 1);
			String statement = getStatementForCompareToolTip();
			RowComparison comparison = new RowComparison(
					new RowComparison.Side(title0, columnNames, Collections.singletonList(selectedRows.get(0).values), false, display)
						.withKeyColumns(getPrimaryKeyColumnIndexes(), getForeignKeyColumnIndexes()).withToolTip(CompareTabs.sqlToolTip(title0, statement))
						.withCharColumns(getCharColumnIndexes()),
					new RowComparison.Side(title1, columnNames, Collections.singletonList(selectedRows.get(1).values), false, display)
						.withKeyColumns(getPrimaryKeyColumnIndexes(), getForeignKeyColumnIndexes()).withToolTip(CompareTabs.sqlToolTip(title1, statement))
						.withCharColumns(getCharColumnIndexes()));
			// both rows are in the table, so either can be made equal to the other one
			CompareDialog.SyncHandler syncHandler = sync.get();
			new CompareDialog(getOwner(), "Compare with Each Other - " + (table instanceof SqlStatementTable? "Result" : table.getUnqualifiedName()), comparison,
					Collections.singletonList(comparison.pair("", selectedRows.get(0).values, selectedRows.get(1).values)), null, null, syncHandler, syncHandler,
					getIgnoredColumnsKey());
		});
		compareMenu.add(compareRows);

		// like all items of this menu, the following ones compare the selected rows (the menu of the table browser compares all rows)
		String selected = selectedRowsSuffix(selectedRows);
		compareMenu.add(createCompareWithCurrentDataItem(selectedRows, selected));
		JMenuItem compareWithResult = createCompareWithResultMenu(selectedRows);
		if (compareWithResult != null) {
			compareMenu.add(compareWithResult);
		}
		compareMenu.add(createCompareWithConnectionMenuItem(selectedRows,
				"Compare with other Database..." + selected,
				"Compares the selected rows with the rows having the same primary key in another database. The connection to it is chosen next.",
				"Select the rows to compare."));
		compareMenu.setToolTipText(compareWithResult != null
				? "Compares the selected rows column by column: with each other, with the current data, with the rows of another result or with the rows in another database."
				: "Compares the selected rows column by column: with each other, with the current data or with the rows in another database.");
		popup.insert(compareMenu, index);
		return Collections.singletonList(compareMenu);
	}

	/**
	 * Gets the suffix of the texts of the compare items of the row context menu, telling the number of selected rows.
	 *
	 * @param selectedRows the selected rows
	 */
	public static String selectedRowsSuffix(List<Row> selectedRows) {
		return selectedRows.size() > 1? " (" + selectedRows.size() + " selected rows)" : "";
	}

	/**
	 * Creates the item "Compare with Current Data", which compares rows with the current ones.
	 *
	 * @param selectedRows the rows to compare, or <code>null</code> for all
	 * @param suffix appended to the item's text
	 */
	private JMenuItem createCompareWithCurrentDataItem(List<Row> selectedRows, String suffix) {
		JMenuItem compareWithCurrentData = createCompareWithCurrentDataMenuItem(selectedRows);
		if (compareWithCurrentData != null) {
			return compareWithCurrentData;
		}
		List<Row> theRows = selectedRows != null? selectedRows : rows == null? new ArrayList<Row>() : rows;
		List<Column> columns = new ArrayList<Column>();
		List<Integer> pkIndexes = new ArrayList<Integer>();
		String reason = tablePrimaryKey(columns, pkIndexes);
		if (reason == null && theRows.isEmpty()) {
			reason = selectedRows != null? "Select the rows to compare." : "There are no rows to compare.";
		}
		compareWithCurrentData = new JMenuItem("Compare with Current Data" + suffix);
		compareWithCurrentData.setToolTipText(reason != null? reason
				: selectedRows != null? "Reads the selected rows again by primary key and compares them with the rows shown."
				: "Reads all rows of this table browser again by primary key and compares them with the rows shown. Rows added since are not found.");
		compareWithCurrentData.setEnabled(reason == null);
		compareWithCurrentData.addActionListener(e -> {
			List<Object[]> values = new ArrayList<Object[]>();
			for (Row r: theRows) {
				values.add(r.values);
			}
			BiFunction<Integer, Object, String> display = (column, value) -> browserContentCellEditor.cellContentToText(column, value);
			CompareWithConnection.compareWithCurrentData(getOwner(), session, table, columns, pkIndexes, getForeignKeyColumnIndexes(), values, selectedRows == null && isRowLimitExceeded(), display,
					// the current rows are read with the column names of the table
					createSyncHandler(true, null, true),
					createReplayHandler("Rows added since they were shown are not included, the rows are read again by primary key."));
		});
		return compareWithCurrentData;
	}

	/**
	 * Creates the submenu "Compare" of the menu of this table browser, which compares all rows
	 * (with the current data, with another result, with the rows in another database).
	 */
	private JMenu createCompareAllRowsMenu() {
		JMenu compareMenu = new JMenu("Compare");
		compareMenu.setIcon(compareIcon);
		// unlike the row context menu, which compares the selected rows
		int n = rows == null? 0 : rows.size();
		String allRows = n == 0? "" : n == 1? " (the row)" : " (all " + n + " rows)";
		compareMenu.add(createCompareWithCurrentDataItem(null, allRows));
		JMenuItem compareWithResult = createCompareWithResultMenu(null);
		if (compareWithResult != null) {
			compareMenu.add(compareWithResult);
		}
		compareMenu.add(createCompareWithConnectionMenuItem(rows == null? new ArrayList<Row>() : new ArrayList<Row>(rows), "Compare with other Database..." + allRows,
				"Compares all rows of this table browser with the rows having the same primary key in another database. The connection to it is chosen next.",
				"There are no rows to compare."));
		compareMenu.setToolTipText(compareWithResult != null
				? "Compares all rows column by column: with the current data, with the rows of another result or with the rows in another database."
				: "Compares all rows of this table browser column by column: with the current data or with the rows in another database.");
		return compareMenu;
	}

	/**
	 * Gets the indexes of the columns of type CHAR (or NCHAR), whose trailing blanks are padding.
	 */
	public Set<Integer> getCharColumnIndexes() {
		Set<Integer> result = new HashSet<Integer>();
		int[] columnTypes = browserContentCellEditor.getColumnTypes();
		for (int i = 0; columnTypes != null && i < columnTypes.length; ++i) {
			if (columnTypes[i] == Types.CHAR || columnTypes[i] == Types.NCHAR) {
				result.add(i);
			}
		}
		return result;
	}

	/**
	 * Identifies the table of the rows whose columns excluded from comparisons are remembered (see {@link CompareDialog}).
	 *
	 * @return the key, or <code>null</code> if the rows don't belong to a table of the data model
	 */
	public String getIgnoredColumnsKey() {
		return table == null || table instanceof SqlStatementTable? null : CompareWithConnection.ignoredColumnsKey(CompareWithConnection.tableName(table));
	}

	/**
	 * Creates the item "Compare with other Database..." that compares rows with the rows having the same primary key in another database.
	 *
	 * @param theRows the rows to compare
	 * @param text the item's text
	 * @param toolTip the item's tool tip if it is enabled
	 * @param noRowsReason the item's tool tip if there are no rows
	 * @return the item
	 */
	public JMenuItem createCompareWithConnectionMenuItem(List<Row> theRows, String text, String toolTip, String noRowsReason) {
		List<Column> columns = new ArrayList<Column>();
		List<Integer> pkIndexes = new ArrayList<Integer>();
		String reason = tablePrimaryKey(columns, pkIndexes);
		if (reason == null && theRows.isEmpty()) {
			reason = noRowsReason;
		}
		JMenuItem compareWithConnection = new JMenuItem(text);
		compareWithConnection.setToolTipText(reason != null? reason : toolTip);
		compareWithConnection.setEnabled(reason == null);
		compareWithConnection.addActionListener(e -> {
			List<Object[]> values = new ArrayList<Object[]>();
			for (Row r: theRows) {
				values.add(r.values);
			}
			BiFunction<Integer, Object, String> display = (column, value) -> browserContentCellEditor.cellContentToText(column, value);
			CompareWithConnection.compare(getOwner(), getDbConnectionDialog(), executionContext, table, columns, pkIndexes, getForeignKeyColumnIndexes(), values, display,
					session, createSyncHandler(true));
		});
		return compareWithConnection;
	}

	/**
	 * Creates a menu to compare this browser's rows with those of another result, or <code>null</code>.
	 *
	 * @param selectedRows the rows to compare, or <code>null</code> for all
	 */
	protected JMenuItem createCompareWithResultMenu(List<Row> selectedRows) {
		return null;
	}

	/**
	 * Creates an item to compare this browser's rows with the current data, or <code>null</code>.
	 *
	 * @param selectedRows the rows to compare, or <code>null</code> for all
	 */
	protected JMenuItem createCompareWithCurrentDataMenuItem(List<Row> selectedRows) {
		return null;
	}

	/**
	 * Gets the statement the rows have been read with, shown in the tool tips of the comparison dialog.
	 *
	 * @return the statement, or <code>null</code> if there is none to show
	 */
	protected String getStatementForCompareToolTip() {
		return null;
	}

	/**
	 * Opens the ways rows have taken into the subset as chains of table browsers.
	 *
	 * @param theRows the rows
	 * @param context the context of the run which has kept the collected rows
	 */
	private void openRowOriginPathFor(final Collection<Row> theRows, final RowOriginContext context) {
		rowOriginOpener.openRowOriginPathFor(theRows, context);
	}

	/**
	 * Lays out the ways of rows into the subset as chains of table browsers. Implemented where
	 * there is a desktop to lay them out on.
	 *
	 * @param paths the paths, each subject first
	 */
	protected void openRowOriginPaths(List<List<RowOriginPath.Step>> paths) {
	}

	/**
	 * Reload rows from {@link #table}.
	 *
	 * @param rows
	 *            to put the rows into
	 * @param loadJob
	 *            cancellation context
	 */
	private void reloadRows0(ResultSet inputResultSet, InlineViewStyle inlineViewStyle, String andCond, final List<Row> parentRows, final Map<String, List<Row>> rows, LoadJob loadJob, int limit, boolean useOLAPLimitation,
			String sqlLimitSuffix, Map<String, Boolean> existingColumnsLowerCase) throws SQLException {
		String sql = "Select ";
		final Quoting quoting = Quoting.getQuoting(session);
		final Set<String> pkColumnNames = new HashSet<String>();
		final Set<String> parentPkColumnNames = new HashSet<String>();
		final boolean selectParentPK = association != null && parentRows != null && parentRows.size() > 1;
		final Set<Integer> unknownColumnIndexes = new HashSet<Integer>();
		int numParentPKColumns = 0;

		if (table instanceof SqlStatementTable || statementForReloading != null) {
			sql = andCond;
			if (!(table instanceof SqlStatementTable)) {
				for (Column pk: rowIdSupport.getPrimaryKey(table, session).getColumns()) {
					pkColumnNames.add(quoting.requote(pk.name));
				}
			} else {
				table.setColumns(new ArrayList<Column>());
			}
		} else {
			String olapPrefix = "Select ";
			String olapSuffix = ") S Where S." + ROWNUMBERALIAS + " <= " + limit;
			boolean limitSuffixInSelectClause = sqlLimitSuffix != null &&
					(sqlLimitSuffix.toLowerCase(Locale.ENGLISH).startsWith("top ") || sqlLimitSuffix.toLowerCase(Locale.ENGLISH).startsWith("first "));
			if (sqlLimitSuffix != null && limitSuffixInSelectClause) {
				sql += (sqlLimitSuffix.replace("%s", Integer.toString(limit))) + " ";
			}
			int colI = 1;
			boolean f = true;
			if (selectParentPK) {
				int i = 0;
				for (Column column: rowIdSupport.getPrimaryKey(association.source, session).getColumns()) {
					String name = quoting.requote(column.name);
					sql += (!f ? ", " : "") + "B." + name + " as B" + i;
					olapPrefix += (!f ? ", " : "") + "S.B" + i;
					++numParentPKColumns;
					++i;
					++colI;
					f = false;
				}
			}
			int i = 0;

			for (Column column : rowIdSupport.getColumns(table, session)) {
				String name = quoting.requote(column.name);
				if (existingColumnsLowerCase != null && !rowIdSupport.isRowIdColumn(column) 
						&& !
						(
						 (existingColumnsLowerCase.containsKey(quoting.unquote(name)) && (quoting.hasCorrectCase(quoting.unquote(name)) || quoting.isQuoted(name)))
								||
						 (existingColumnsLowerCase.containsKey(quoting.unquote(name).toLowerCase(Locale.ENGLISH)) 
								 && Boolean.TRUE.equals(existingColumnsLowerCase.get(quoting.unquote(name).toLowerCase(Locale.ENGLISH)))))) {
					sql += (!f ? ", " : "") + "'?' as A" + i;
					unknownColumnIndexes.add(colI);
				} else {
					sql += (!f ? ", " : "") + "A." + name + " as A" + i;
				}
				olapPrefix += (!f ? ", " : "") + "S.A" + i;
				++i;
				++colI;
				f = false;
			}
			f = true;
			if (selectParentPK) {
				int j = 0;
				for (Column pk: rowIdSupport.getPrimaryKey(association.source, session).getColumns()) {
					parentPkColumnNames.add(quoting.requote(pk.name));
					++j;
					f = false;
				}
			}
			int j = 0;
			for (Column pk: rowIdSupport.getPrimaryKey(table, session).getColumns()) {
				pkColumnNames.add(quoting.requote(pk.name));
				++j;
				f = false;
			}
			if (useOLAPLimitation) {
				sql += ", row_number() over(";
				if (useOLAPLimitation) {
					sql += "order by -1"; // + orderBy;
				}
				sql += ") as " + ROWNUMBERALIAS + "";
			}
			sql += " From ";
			if (association != null) {
				sql += qualifiedTableName(association.source, quoting) + " B join ";
			}
			sql += qualifiedTableName(table, quoting) + " A";
			if (association != null) {
				if (association.reversed) {
					sql += " on " + association.getUnrestrictedJoinCondition();
				} else {
					sql += " on " + SqlUtil.reversRestrictionCondition(association.getUnrestrictedJoinCondition());
				}
			}

			boolean whereExists = false;
			if (parentRows != null && !parentRows.isEmpty()) {
				if (association != null && parentRows.get(0).rowId.length() == 0) {
					throw new SqlException("Missing primary key for table: \"" + Quoting.staticUnquote(association.source.getName()) + "\"\n"
							+ "Resolution: define the primary key manually using the data model editor.", "", null);
				}
				if (parentRows.size() == 1) {
					sql += " Where (" + parentRows.get(0).rowId + ")";
				} else {
					StringBuilder sb = new StringBuilder();
					if (inlineViewStyle != null && association != null) {
						sb.append(" join ");
						List<String> columnNames = new ArrayList<String>();
						Set<String> nullables = new HashSet<>();
						for (Column pkColumn: rowIdSupport.getPrimaryKey(association.source, session).getColumns()) {
							columnNames.add(pkColumn.name);
							if (pkColumn.isNullable) {
								nullables.add(pkColumn.name);
							}
						}
						String[] columnNamesAsArray = columnNames.toArray(new String[columnNames.size()]);
						sb.append(inlineViewStyle.head(columnNamesAsArray));
						int rowNumber = 0;
						for (Row parentRow: parentRows) {
							if (rowNumber > 0) {
								sb.append(inlineViewStyle.separator());
							}
							sb.append(inlineViewStyle.item(parentRow.primaryKey, columnNamesAsArray, rowNumber));
							++rowNumber;
						}
						sb.append(inlineViewStyle.terminator("C", columnNamesAsArray));
						sb.append(" on (");
						boolean f2 = true;
						for (String pkColumnName: columnNames) {
							if (!f2) {
								sb.append(" and ");
							}
							if (nullables.contains(pkColumnName)) {
								sb.append("(B." + pkColumnName + " = " + "C." + pkColumnName + " or (B." + pkColumnName + " is null and A." + pkColumnName + " is null))");
							} else {
								sb.append("B." + pkColumnName + " = " + "C." + pkColumnName);
							}
							f2 = false;
						}
						sb.append(")");
					} else {
						for (Row parentRow: parentRows) {
							if (sb.length() == 0) {
								sb.append(" Where ((");
							} else {
								sb.append(" or (");
							}
							sb.append(parentRow.rowId).append(")");
						}
						sb.append(")");
					}
					sql += sb.toString();
				}
				whereExists = true;
			}
			if (andCond.trim().length() > 0) {
				sql += (whereExists ? " and" : " Where") + " (" + (andCond) + ")";
			}
			olapPrefix += " From (";
			if (useOLAPLimitation) {
				sql = olapPrefix + sql + olapSuffix;
			}
			if (sqlLimitSuffix != null && !limitSuffixInSelectClause) {
				sql += " " + (sqlLimitSuffix.replace("%s", Integer.toString(limit)));
			}
		}

		if (sql.length() > 0 || inputResultSet != null) {
			final Map<Integer, Integer> pkPosToColumnPos = new HashMap<Integer, Integer>();
			if (!(table instanceof SqlStatementTable) && statementForReloading == null) {
				List<Column> pks = rowIdSupport.getPrimaryKey(table, session).getColumns();
				List<Column> columns = rowIdSupport.getColumns(table, session);
				for (int i = 0; i < columns.size(); ++i) {
					Column column = columns.get(i);
					for (int j = 0; j < pks.size(); ++j) {
						if (column.name.equals(pks.get(j).name)) {
							pkPosToColumnPos.put(j, i);
							break;
						}
					}
				}
			}
			final int finalNumParentPKColumns = numParentPKColumns;
			AbstractResultSetReader reader = new AbstractResultSetReader() {
				Map<Integer, Integer> typeCache = new HashMap<Integer, Integer>();
				int rowNr = 0;

				@Override
				public void init(ResultSet resultSet) throws SQLException {
					ResultSetMetaData metaData = getMetaData(resultSet);
					int columnCount = Math.max(0, metaData.getColumnCount());
					if (table instanceof SqlStatementTable) {
						for (int ci = 1; ci <= columnCount; ++ci) {
							table.getColumns().add(new Column(metaData.getColumnLabel(ci), metaData.getColumnTypeName(ci), -1, -1));
						}
					}
					int[] columnTypes = new int[columnCount];
					String[] columnTypeNames = new String[columnCount];
					for (int ci = 1 + finalNumParentPKColumns; ci <= columnCount; ++ci) {
						if (metaData instanceof MemorizedResultSetMetaData) {
							columnTypes[ci - 1 - finalNumParentPKColumns] = ((MemorizedResultSetMetaData) metaData).types[ci - 1];
							columnTypeNames[ci - 1 - finalNumParentPKColumns] = ((MemorizedResultSetMetaData) metaData).typeNames[ci - 1];
						} else {
							columnTypes[ci - 1 - finalNumParentPKColumns] = metaData.getColumnType(ci);
							columnTypeNames[ci - 1 - finalNumParentPKColumns] = metaData.getColumnTypeName(ci);
						}
					}
					synchronized (rowColumnTypes) {
						rowColumnTypes.clear();
						for (int ci = 0; ci < columnCount; ++ci) {
							rowColumnTypes.add(columnTypes[ci]);
						}
					}
					browserContentCellEditor = new BrowserContentCellEditor(columnTypes, columnTypeNames, session);
					onContentCellEditorCreated(browserContentCellEditor);
				}

				@Override
				public void readCurrentRow(ResultSet resultSet) throws SQLException {
					int i = 1, vi = 0;
					String parentRowId = "";
					if (selectParentPK) {
						Object v[] = new Object[rowIdSupport.getPrimaryKey(association.source, session).getColumns().size()];
						for (Column column: rowIdSupport.getPrimaryKey(association.source, session).getColumns()) {
							parentRowId = readRowFromResultSet(parentPkColumnNames, resultSet, i, vi, parentRowId, v, column, null, null, unknownColumnIndexes);
							++i;
							++vi;
						}
					} else {
						if (parentRows != null && parentRows.size() == 1) {
							parentRowId = parentRows.get(0).rowId;
						}
					}

					Map<String, String> pkColumn = new HashMap<String, String>();
					Map<String, String> pkColumnValue = new HashMap<String, String>();

					Object v[] = new Object[rowIdSupport.getColumns(table, session).size()];
					vi = 0;
					for (Column column: rowIdSupport.getColumns(table, session)) {
						readRowFromResultSet(pkColumnNames, resultSet, i, vi, "", v, column, pkColumn, pkColumnValue, unknownColumnIndexes);
						++i;
						++vi;
					}

					String rowId = "";
					String[] primaryKey = null;
					PrimaryKey primaryKeys = rowIdSupport.getPrimaryKey(table, session);
					if (primaryKeys != null && resultSetType == null) {
						int pkPos = 0;
						primaryKey = new String[primaryKeys.getColumns().size()];
						for (Column column : primaryKeys.getColumns()) {
							if (rowId.length() > 0) {
								rowId += " and ";
							}
							rowId += pkColumn.get(column.name);
							Integer colPos = pkPosToColumnPos.get(pkPos);
							if (colPos != null) {
								primaryKey[pkPos] = pkColumnValue.get(column.name);
							}
							++pkPos;
						}
					} else {
						rowId = Integer.toString(++rowNr);
					}

					List<Row> cRows = rows.get(parentRowId);
					if (cRows == null) {
						cRows = new ArrayList<Row>();
						rows.put(parentRowId, cRows);
					}
					cRows.add(new Row(rowId, primaryKey, v));
				}

				private String readRowFromResultSet(final Set<String> pkColumnNames, ResultSet resultSet, int i, int vi, String rowId, Object[] v, Column column, Map<String, String> pkColumn, Map<String, String> pkColumnValue, Set<Integer> unknownColumnIndexes)
						throws SQLException {
					Object value = "";
					if (unknownColumnIndexes.contains(i)) {
						value = new UnknownValue() {
							@Override
							public String toString() {
								return "?";
							}
						};
					} else {
						int type = SqlUtil.getColumnType(session.dbms, resultSet, getMetaData(resultSet), i, typeCache);
						Object lob = null;
						if (type == 0) {
							lob = resultSet.getObject(i);
						}
						CellContentConverter cellContentConverter = getCellContentConverter(resultSet, session, session.dbms);
						if (type == Types.BLOB || type == Types.CLOB || type == Types.NCLOB || type == Types.SQLXML
							|| (type == 0 &&
								(lob instanceof Blob || lob instanceof Clob || lob instanceof SQLXML)
								)) {
							Object object = cellContentConverter.getObject(resultSet, i);
							if (object == null || resultSet.wasNull()) {
								value = null;
							} else {
								boolean isBlob = object instanceof Blob;
								Object lobValue = toLobRender(object);
								if (lobValue != null) {
									object = cellContentConverter.getObject(resultSet, i);
								}
								String smallLob = CellContentConverter.getSmallLob(object, session.dbms, MAXBLOBLENGTH, MAXCLOBLENGTH);
								if (smallLob != null && lobValue != null) {
									if (isBlob) {
										lobValue = new SQLValue() {
											@Override
											public String getSQLExpression() {
												return smallLob;
											}
											@Override
											public String toString() {
												return smallLob;
											}
										};
									} else {
										// small text LOB (CLOB/XML): keep it exportable (SQLValue) and let the
										// LOB viewer recognize it, carrying the complete small text for inline display.
										lobValue = new LobCellValue(smallLob, lobValue.toString());
									}
								}
								if (lobValue != null) {
									value = lobValue;
								}
							}
						} else {
							Object o;
							try {
								o = cellContentConverter.getObject(resultSet, i);
								if (o instanceof byte[]) {
									final long length = ((byte[]) o).length;
									StringBuilder sb = new StringBuilder();
									int j;
									for (j = 0; j < length && j < 16; ++j) {
										byte b = ((byte[]) o)[j];
										sb.append(" ");
										sb.append(CellContentConverter.hexChar[(b >> 4) & 15]);
										sb.append(CellContentConverter.hexChar[b & 15]);
									}
									if (j < length) {
										sb.append("... " + length + " bytes");
									}
									final String content = sb.toString();
									final byte[] finalO = (byte[]) o;
									o = new BinValue() {
										@Override
										public String toString() {
											return "<Bin>" + content;
										}

										@Override
										public byte[] getContent() {
											return finalO;
										}
									};
								}
							} catch (Throwable e) {
								o = "ERROR: " + e.getClass().getName() + ": " + e.getMessage();
							}
							boolean isPK = false;
							if (pkColumnNames.isEmpty()) {
								isPK = type != Types.BLOB && type != Types.CLOB && type != Types.DATALINK && type != Types.JAVA_OBJECT && type != Types.NCLOB
										&& type != Types.NULL && type != Types.OTHER && type != Types.REF && type != Types.SQLXML && type != Types.STRUCT;
							}
							if (pkColumnNames.contains(quoting.requote(column.name)) || isPK) {
								String cVal = cellContentConverter.toSql(o instanceof BinValue? ((BinValue) o).getContent() : o);
								String pkValue = "B." + quoting.requote(column.name) + ("null".equalsIgnoreCase(cVal)? " is null" : ("=" + cVal));
								if (pkColumn != null) {
									pkColumn.put(column.name, pkValue);
								}
								if (pkColumnValue != null) {
									pkColumnValue.put(column.name, cVal);
								}
								rowId += (rowId.length() == 0 ? "" : " and ") + pkValue;
							}
							if (o == null || resultSet.wasNull()) {
								value = null;
							}
							if (o != null) {
								value = o;
							}
						}
					}
					v[vi] = value;
					return rowId;
				}
			};
			if (inputResultSet != null) {
				reader.init(inputResultSet);
				while (inputResultSet.next()) {
					reader.readCurrentRow(inputResultSet);
				}
				inputResultSet.close();
			}
			else {
				session.executeQuery(sql, reader, null, loadJob, limit);
			}
		}
	}

	/**
	 * True if row-limit is exceeded.
	 */
	private boolean isLimitExceeded = false;
	private boolean isClosureLimitExceeded = false;

	/**
	 * Show single row in special view?
	 */
	protected boolean noSingleRowDetailsView = false;
	protected boolean useClassicSingleRowDetailsView = false;
	protected String singleRowDetailsViewTitel = "Single Row Details";

	/**
	 * Parent having row-limit exceeded.
	 */
	private RowBrowser parentWithExceededLimit() {
		RowBrowser parent = getParentBrowser();

		while (parent != null) {
			if (parent.browserContentPane.isLimitExceeded) {
				return parent;
			}
			parent = parent.browserContentPane.getParentBrowser();
		}

		return null;
	}

	public static class TableModelItem {
		public final int blockNr;
		public final double inheritedBlockNumber;
		public final Object value;
		private final int sqlType;
		private String valueAsString = null;

		public TableModelItem(int blockNr, double inheritedBlockNumber, Object value, int sqlType) {
			this.blockNr = blockNr;
			this.inheritedBlockNumber = inheritedBlockNumber;
			this.value = value;
			this.sqlType = sqlType;
		}

		@Override
		public String toString() {
			if (valueAsString == null) {
				if (value == null || value == UIUtil.NULL) {
					valueAsString = UIUtil.NULL;
				} else {
					String suffix = "  ";
					if (value instanceof Double) {
	//					valueAsString = SqlUtil.toString((Double) value);
						valueAsString = UIUtil.format((Double) value);
					} else if (value instanceof Float) {
						valueAsString = UIUtil.format((double) (Float) value);
					} else if (value instanceof Long) {
						valueAsString = UIUtil.format((long) (Long) value);
					} else if (value instanceof Integer) {
						valueAsString = UIUtil.format((long) (Integer) value);
					} else if (value instanceof Short) {
						valueAsString = UIUtil.format((long) (Short) value);
					} else if (value instanceof BigDecimal && ((BigDecimal) value).scale() >= 0) {
						try {
							valueAsString = UIUtil.format((BigDecimal) value);
						} catch (Exception e) {
							valueAsString = String.valueOf(value);
							suffix = "";
						}
					} else if (value instanceof BigDecimal || value instanceof BigInteger) {
						try {
							valueAsString = NumberFormat.getInstance().format(value);
						} catch (Exception e) {
							valueAsString = String.valueOf(value);
							suffix = "";
						}
					} else {
						valueAsString = String.valueOf(value);
						valueAsString = UIUtil.indicateLeadingAndTrailingSpaces(valueAsString, sqlType == Types.CHAR || sqlType == Types.NCHAR);
						if ((sqlType != Types.DOUBLE && sqlType != Types.NUMERIC && sqlType != Types.DECIMAL)
								||
							!isNanOrInf(valueAsString)) {
							suffix = "";
						}
					}
					if (value instanceof Timestamp || value instanceof Date) {
						final long time = value instanceof Date? ((Date) value).getTime() : ((Timestamp) value).getTime();
				        if (time == SqlUtil.PG_NEGATIVE_INFINITY || time == SqlUtil.PG_NEGATIVE_SMALLER_INFINITY) {
				        	valueAsString = "-Infinity";
				        }
				        if (time == SqlUtil.PG_POSITIVE_INFINITY || time == SqlUtil.PG_POSITIVE_SMALLER_INFINITY) {
				        	valueAsString = "Infinity";
				        }
					}
					valueAsString = " " + (valueAsString.replace('\n', (char) 182).replace("\r", "")) + suffix;
					// TODO get rid of suffix " ". Set valueAsString = value if valueAsString.equals(value)
				}
			}
			return valueAsString;
		}

		private static Pattern p = Pattern.compile("(NaN|Infinity|\\-Infinity)", Pattern.CASE_INSENSITIVE);
		
		private boolean isNanOrInf(String valueAsString) {
			Matcher m = p.matcher(valueAsString);
			return m.matches();
		}
	}

	private int lastLimit;
	private boolean lastLimitExceeded;
	private boolean lastClosureLimitExceeded;
	private boolean isUpdatingTableModel;
	private boolean isDeselecting;
	public Set<Integer> foundColumn = new HashSet<Integer>();

	/**
	 * Updates the model of the {@link #rowsTable}.
	 */
	private void updateTableModel() {
		updateTableModel(lastLimit, lastLimitExceeded, lastClosureLimitExceeded);
	}

	/**
	 * Updates the model of the {@link #rowsTable}.
	 *
	 * @param limit
	 *            row limit
	 * @param limitExceeded
	 */
	private void updateTableModel(int limit, boolean limitExceeded, boolean closureLimitExceeded) {
		try {
			isUpdatingTableModel = true;
			doUpdateTableModel(limit, limitExceeded, closureLimitExceeded);
		} finally {
			isUpdatingTableModel = false;
		}
	}

	private boolean dontPaintSortIcon = false;
	private boolean tableColumnsInitialized = false;
	
	private void doUpdateTableModel(int limit, boolean limitExceeded, boolean closureLimitExceeded) {
		lastLimit = limit;
		lastLimitExceeded = limitExceeded;
		lastClosureLimitExceeded = closureLimitExceeded;
		pkColumns.clear();
		
		LinkedHashMap<Integer, Integer> bluePrint = null;
		
		if (tableColumnsInitialized) {
			if (rowsTable.getRowCount() > 0) {
				bluePrint = new LinkedHashMap<>();
				for (int i = 0; i < rowsTable.getColumnCount(); i++) {
					TableColumn column = rowsTable.getColumnModel().getColumn(i);
					bluePrint.put(column.getModelIndex(), column.getPreferredWidth());
				}
			}
		}
		tableColumnsInitialized = true;

		LinkedHashMap<Integer, Integer> columnConfig = null;
		columnConfig = new LinkedHashMap<>();
		for (int i = 0; i < rowsTable.getColumnCount(); i++) {
			TableColumn column = rowsTable.getColumnModel().getColumn(i);
			columnConfig.put(column.getModelIndex(), column.getPreferredWidth());
		}
		
		if (UIUtil.plaf.isFlat) {
			JTextField f = ((JTextField) andCondition.getEditor().getEditorComponent());
			andCondition.setBackground(f.getText().trim().isEmpty()? new JComboBox<>().getBackground() : Colors.Color_255_255_205);
		}

		Rectangle tablePosition;
		if (singleRowDetailsView != null) {
			tablePosition = singleRowDetailsView.getVisibleRect();
		} else {
			tablePosition = null;
		}

		List<Column> columns = new ArrayList<Column>(rowIdSupport.getColumns(table, session, !rows.isEmpty()));
		String[] columnNames = new String[columns.size()];
		final Set<String> pkColumnNames = new HashSet<String>();
		if (rowIdSupport.getPrimaryKey(table, session, !rows.isEmpty()) != null) {
			for (Column pk : rowIdSupport.getPrimaryKey(table, session, !rows.isEmpty()).getColumns()) {
				pkColumnNames.add(pk.name);
			}
		}
		for (int i = 0; i < columnNames.length; ++i) {
			columnNames[i] = columns.get(i).name;
			if ("".equals(columnNames[i])) {
				columnNames[i] = " ";
			}
			if (pkColumnNames.contains(columnNames[i])) {
				pkColumns.add(i);
			}
		}

		fkColumns.clear();
		final Set<String> fkColumnNames = new HashSet<String>();
		for (Association a: table.associations) {
			if (a.isInsertDestinationBeforeSource()) {
				Map<Column, Column> m = a.createSourceToDestinationKeyMapping();
				for (Column fkColumn: m.keySet()) {
					fkColumnNames.add(fkColumn.name);
				}
			}
		}
		if (rowIdSupport.getPrimaryKey(table, session, !rows.isEmpty()) != null) {
			for (Column pk : rowIdSupport.getPrimaryKey(table, session, !rows.isEmpty()).getColumns()) {
				pkColumnNames.add(pk.name);
			}
		}
		Set<String> fkColumnNamesNormalized = fkColumnNames.stream().map(Quoting::normalizeIdentifier).collect(Collectors.toSet());
		for (int i = 0; i < columnNames.length; ++i) {
			if (fkColumnNamesNormalized.contains(Quoting.normalizeIdentifier(columnNames[i]))) {
				fkColumns.add(i);
			}
		}

		for (int i = 0; i < columnNames.length; ++i) {
			if (alternativeColumnLabels != null && i < alternativeColumnLabels.length) {
				if (alternativeColumnLabels[i] != null) {
					columnNames[i] = alternativeColumnLabels[i];
				}
			}
		}
		
		DefaultTableModel dtm;
		findColumnsLabel.setEnabled(true);
		singleRowDetailsView = null;
		singleRowViewScrollPaneContainer.setVisible(false);
		rowsTableContainerPanel.setVisible(true);
		updateRowInSubsetLabel();
		boolean noFilter = true;
		int rn = 0;
		if (true /* rows.size() != 1 || isEditMode || noSingleRowDetailsView */) {
			noFilter = false;
			Map<String, Integer> columnNameMap = new HashMap<String, Integer>();
			for (int i = 0; i < columns.size(); ++i) {
				columnNameMap.put(columnNames[i], i);
			}
			String[] uqColumnNames = new String[columnNames.length];
			for (int i = 0; i < uqColumnNames.length; ++i) {
				if (columnNames[i] != null) {
					uqColumnNames[i] = Quoting.staticUnquote(columnNames[i]);
					if (uqColumnNames[i].isEmpty()) {
						uqColumnNames[i] = " ";
					}
				}
			}
			dtm = new DefaultTableModel(uqColumnNames, 0) {
				@Override
				public boolean isCellEditable(int row, int column) {
					Row r = null;
					if (row < rows.size()) {
						r = rows.get(row);
					}
					Table type = getResultSetTypeForColumn(column);
					if ((isEditMode || browserContentCellEditor.isInDetailsView()) && r != null && (r.rowId != null && !r.rowId.isEmpty()) && browserContentCellEditor.isEditable(type, column, r.values[column]) && isPKComplete(type, r)) {
						return !rowIdSupport.getPrimaryKey(type, session).getColumns().isEmpty();
					}
					return false;
				}

				@Override
				public void setValueAt(Object aValue, int row, int column) {
					String text = aValue.toString();
					Row theRow = null;
					if (row < rows.size()) {
						theRow = rows.get(row);
						Object content = browserContentCellEditor.textToContent(column, text, theRow.values[column]);
						if (content != BrowserContentCellEditor.INVALID) {
							if (!browserContentCellEditor.cellContentToText(column, theRow.values[column]).equals(text)) {
								Table type = getResultSetTypeForColumn(column);
								if (resultSetType != null) {
									theRow = createRowWithNewID(theRow, type);
								}
								Object oldContent = theRow.values[column];
								theRow.values[column] = content;
								final String updateStatement = SQLDMLBuilder.buildUpdate(type, theRow, false, column, session);
								theRow.values[column] = oldContent;
								updateMode("updating", null);
								browserContentCellEditor.setLoading(true);

								getRunnableQueue().add(new RunnableWithPriority() {
									private Exception exception;

									@Override
									public void run() {
										final Object context = new Object();
										ActionListener listener = new ActionListener() {
											@Override
											public void actionPerformed(ActionEvent e) {
												CancellationHandler.cancelSilently(context);
											}
										};
										cancelLoadButton.addActionListener(listener);
										Connection con = null;
										Boolean oldAutoCommit = null;
										try {
											con = session.getConnection();
											oldAutoCommit = con.getAutoCommit();
											con.setAutoCommit(false);
											long rc = session.execute(updateStatement, context, false);
											if (rc == 0) {
												throw new SqlException("No row found. Transaction rolled back. (UpdateCount is 0)", updateStatement, null);
											} else if (rc > 1) {
												throw new SqlException("More than one row found. Transaction rolled back. (UpdateCount is " + rc + ")", updateStatement, null);
											}
											con.commit();
										} catch (Exception e) {
											if (con != null) {
												session.markConnectionAsPotentiallyInvalid(con);
												try {
													con.rollback();
												} catch (SQLException e1) {
													// ignore
												}
											}
											exception = e;
										} finally {
											if (con != null && oldAutoCommit != null) {
												try {
													con.setAutoCommit(oldAutoCommit);
												} catch (SQLException e1) {
													// ignore
												}
											}
											CancellationHandler.reset(context);
											cancelLoadButton.removeActionListener(listener);
										}
										UIUtil.invokeLater(new Runnable() {
											@Override
											public void run() {
												if (exception != null && !(exception instanceof CancellationException)) {
													UIUtil.showException(BrowserContentPane.this, "Error", exception);
													updateMode("table", null);
													++currentEditState;
												} else {
													reloadRows();
												}
											}
										});
									}

									@Override
									public int getPriority() {
										return 50;
									}
								});
							}
						} else {
							getToolkit().beep();
						}
					}
				}
			};
			
			boolean stripHour[] = new boolean[columns.size()];
			final String HOUR = " 00:00:00.0";
			for (int i = 0; i < columns.size(); ++i) {
				stripHour[i] = true;
				for (Row row : rows) {
					Object value = row.values[i];
					if (value == null) {
						continue;
					}
					if (!(value instanceof java.sql.Date) && !(value instanceof java.sql.Timestamp)) {
						stripHour[i] = false;
						break;
					}
					String asString = value.toString();
					if (asString.endsWith(HOUR)) {
						continue;
					}
					stripHour[i] = false;
					break;
				}
			}

			int[] columnTypes = null;
			if (browserContentCellEditor != null) {
				columnTypes = browserContentCellEditor.getColumnTypes();
			}
			for (Row row : rows) {
				Object[] rowData = new Object[columns.size()];
				for (int i = 0; i < columns.size(); ++i) {
					rowData[i] = row.values[i];
					if (rowData[i] instanceof PObjectWrapper) {
						rowData[i] = ((PObjectWrapper) rowData[i]).getValue();
					}
					if (rowData[i] == null) {
						rowData[i] = UIUtil.NULL;
					} else if (rowData[i] instanceof UnknownValue) {
						rowData[i] = UNKNOWN;
					}
					if (stripHour[i] && (rowData[i] instanceof java.sql.Date || rowData[i] instanceof java.sql.Timestamp)) {
						final long time = rowData[i] instanceof Date? ((Date) rowData[i]).getTime() : ((Timestamp) rowData[i]).getTime();
						if (time == SqlUtil.PG_NEGATIVE_INFINITY || time == SqlUtil.PG_NEGATIVE_SMALLER_INFINITY) {
							continue;
						}
						if (time == SqlUtil.PG_POSITIVE_INFINITY || time == SqlUtil.PG_POSITIVE_SMALLER_INFINITY) {
							continue;
						}
						String asString = rowData[i].toString();
						int endIndex = asString.length() - HOUR.length();
						if (endIndex > 0) {
							rowData[i] = asString.substring(0, endIndex);
						}
					}
				}
				if (tableContentViewFilter != null) {
					tableContentViewFilter.filter(rowData, columnNameMap);
				}
				for (int i = 0; i < columns.size(); ++i) {
					TableModelItem item = new TableModelItem(row.getParentModelIndex(), row.getInheritedParentModelIndex(), rowData[i],
							columnTypes == null || columnTypes.length >= i? 
									0: columnTypes[i]);
					rowData[i] = item;
				}
				dtm.addRow(rowData);
				if (++rn >= limit) {
					break;
				}
			}

			inplaceEditorTextField = new JTextField();
			//set the editor as default on every column
			inplaceEditorTextField.setBorder(new LineBorder(Colors.Color_0_0_0) {
				int spWidth = inplaceEditorTextField.getFontMetrics(inplaceEditorTextField.getFont()).stringWidth(" ");
				public Insets getBorderInsets(Component c, Insets insets) {
					Insets myInsets = super.getBorderInsets(c, insets);
					return new Insets(myInsets.top, myInsets.left + spWidth + (UIUtil.plaf.isFlat? 2 : 0), myInsets.bottom, myInsets.right);
				}
			});
		    DefaultCellEditor anEditor = new DefaultCellEditor(inplaceEditorTextField) {
				@Override
				public Component getTableCellEditorComponent(JTable table, Object value, boolean isSelected, int row, int column) {
					if (table != rowsTable) {
						column = table.convertColumnIndexToModel(column);
						if (column == 0) {
							return null;
						}
						int h = row;
						row = column - 1;
						column = h;
					}
					inplaceEditorcurrentRow = -1;
					if (row < rows.size()) {
						Row r = rows.get(rowsTable.getRowSorter().convertRowIndexToModel(row));
						inplaceEditorcurrentRow = rowsTable.getRowSorter().convertRowIndexToModel(row);
						int convertedColumnIndex = rowsTable.convertColumnIndexToModel(column);
						if (r != null) {
							value = browserContentCellEditor.cellContentToText(convertedColumnIndex, r.values[convertedColumnIndex]);
						}
					}
					return super.getTableCellEditorComponent(table, value, isSelected, row, column);
				}
			};
			anEditor.setClickCountToStart(1);
			for (int i = 0; i < rowsTable.getColumnCount(); i++) {
			   rowsTable.setDefaultEditor(rowsTable.getColumnClass(i), anEditor);
		    }
			rowsTable.setDefaultEditor(Object.class, anEditor);

			List<? extends SortKey> sortKeys = new ArrayList(rowsTable.getRowSorter().getSortKeys());
			List<Object> filterContent = new ArrayList<Object>();
			if (filterHeader != null) {
				try {
					for (int i = 0; i < rowsTable.getColumnCount(); ++i) {
						filterContent.add(filterHeader.getFilterEditor(i).getContent());
					}
				} catch (Exception e) {
					// ignore
				}
			}

			rowsTable.setModel(dtm);
			rowsTable.getSelectionModel().clearSelection();
			rowsTable.setRowHeight(initialRowHeight);

			noRowsFoundPanel.setVisible(dtm.getRowCount() == 0 && getAndConditionText().length() > 0);

			final int defaultSortColumn = getDefaultSortColumn();

			TableRowSorter<TableModel> sorter = new RowTableRowSorter(dtm, defaultSortColumn);
			sorter.addRowSorterListener(new RowSorterListener() {
				@Override
				public void sorterChanged(RowSorterEvent e) {
					if (e.getType() == RowSorterEvent.Type.SORTED) {
						List<RowBrowser> chBrs = getChildBrowsers();
						if (chBrs != null) {
							for (RowBrowser chBr: chBrs) {
								if (chBr.browserContentPane != null) {
									if (chBr.browserContentPane.rowsTable != null) {
										final RowSorter chSorter = chBr.browserContentPane.rowsTable.getRowSorter();
										if (chSorter instanceof TableRowSorter) {
											UIUtil.invokeLater(new Runnable() {
												@Override
												public void run() {
													((TableRowSorter) chSorter).sort();
												}
											});
										}
									}
								}
							}
						}
					}
				}
			});
			rowsTable.setRowSorter(sorter);
			try {
				if (!sortKeys.isEmpty()) {
					rowsTable.getRowSorter().setSortKeys(sortKeys);
				} else {
					List<SortKey> sk = new ArrayList<SortKey>();
					if (defaultSortColumn >= 0) {
						sk.add(new SortKey(defaultSortColumn, SortOrder.ASCENDING));
					}
					rowsTable.getRowSorter().setSortKeys(sk);
				}
				if (filterHeader != null) {
					for (int i = 0; i < rowsTable.getColumnCount(); ++i) {
						filterHeader.getFilterEditor(i).setContent(filterContent.get(i));
					}
				}
			} catch (Exception e) {
				// ignore
			}
		}
		if (rows.size() == 1 && !noSingleRowDetailsView) {
			if (useClassicSingleRowDetailsView) {
				final boolean deselect = !getAndConditionText().equals("")
						&& rows.size() == 1;
					singleRowDetailsView = new DetailsView(Collections.singletonList(rows.get(0)), 1, dataModel, BrowserContentPane.this.table, 0, null, false, false, rowIdSupport, deselect, alternativeColumnLabels, alternativeColumnLabelsFull, session, browserContentCellEditor, rowsTable.getModel()) {
						@Override
						protected void onRowChanged(int row) {
						}
						@Override
						protected void onClose() {
						}
						@Override
						protected void onSelectRow(Row row) {
						}
						@Override
						protected void waitLoading() {
						}
						@Override
						protected boolean isLobViewerSupported() {
							return true;
						}
						@Override
						protected void onOpenLobViewer(Row row, int columnModelIndex, Object cellValue) {
							openLobViewer(row, columnModelIndex, this);
						}
						@Override
						protected void requestLobContentType(Row row, int columnModelIndex, Object cellValue, Object context,
								java.util.function.Consumer<LobContentType> onResult) {
							retrieveLobContentType(row, columnModelIndex, context, onResult);
						}
						@Override
						protected boolean isLobReloadable(Row row, int columnModelIndex) {
							return BrowserContentPane.this.isLobReloadable(row, columnModelIndex);
						}
						@Override
						protected void requestLobImagePreview(Row row, int columnModelIndex, Object cellValue, int maxWidth, int maxHeight, Object context,
								java.util.function.Consumer<java.awt.image.BufferedImage> onImage) {
							retrieveLobImagePreview(row, columnModelIndex, cellValue, maxWidth, maxHeight, context, onImage);
						}
						@Override
						protected void requestZipSingleEntryType(Row row, int columnModelIndex, Object cellValue, Object context,
								java.util.function.Consumer<LobContentType> onResult) {
							retrieveZipSingleEntryType(row, columnModelIndex, context, onResult);
						}
					};
					((DetailsView) singleRowDetailsView).setSortColumns(currentRowsSortedReference == null? sortColumnsCheckBox.isSelected() : currentRowsSortedReference.get());
			        dtm = new DefaultTableModel(new String[] { singleRowDetailsViewTitel }, 0) {
						@Override
						public boolean isCellEditable(int row, int column) {
							return false;
						}
					};
					findColumnsLabel.setEnabled(false);

					for (Row row : rows) {
						dtm.addRow(new Object[] { row });
						if (++rn >= limit) {
							break;
						}
					}
					rowsTable.setModel(dtm);

					JPanel detailsPanel = new JPanel(new java.awt.BorderLayout(0, 0)) {
						@Override
						public void paint(Graphics graphics) {
							super.paint(graphics);
							if (!(graphics instanceof Graphics2D)) {
								return;
							}
							if (rows.size() == 1 && BrowserContentPane.this.rowsClosure.tempClosure.size() > 1 && BrowserContentPane.this.rowsClosure.tempClosure.contains(rows.get(0))) {
								Rectangle visRect = singleRowViewContainterPanel.getVisibleRect();

								Graphics2D g2d = (Graphics2D) graphics;
								g2d.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
								g2d.setStroke(new BasicStroke(1));

								int width = (int) (visRect.width * 1.4);

								g2d.setColor(Colors.Color_255_0_0_20);
								int[] x = new int[2];
								int[] y = new int[2];
								x[0] = (int) visRect.getMinX();
								y[0] = (int) visRect.getMinY();
								x[1] = (int) visRect.getMinX() + width;
								y[1] = (int) visRect.getMaxY();
								GradientPaint paint = new GradientPaint(
										x[0], y[0], Colors.Color_255_0_0_20,
										x[0] + width, y[1], Colors.Color_255_0_0_0);
								g2d.setPaint(paint);
								g2d.fillRect(x[0], y[0], x[1] - x[0], y[1] - y[0]);
								g2d.setPaint(null);
							}
							// the view shows one row, so the marker goes down the entire left edge.
							// Its own visible area, not the one of the container above it: the
							// rectangle has to be in the coordinates this is painted in
							if (isSingleRowInSubset()) {
								Rectangle visRect = getVisibleRect();
								Graphics2D g2d = (Graphics2D) graphics;
								g2d.setPaint(null);
								g2d.setColor(isSingleRowSubject()? Colors.rowIsSubjectMarkerColor : Colors.rowInSubsetMarkerColor);
								g2d.fillRect(0, (int) visRect.getMinY(),
										ROW_ORIGIN_MARKER_WIDTH, (int) visRect.getHeight());
							}
						}
					};
					detailsPanel.add(((DetailsView) singleRowDetailsView).getDetailsPanel(), java.awt.BorderLayout.CENTER);
					GridBagConstraints gridBagConstraints = new java.awt.GridBagConstraints();
			        gridBagConstraints.gridx = 1;
			        gridBagConstraints.gridy = 1;
			        gridBagConstraints.weightx = 1;
			        gridBagConstraints.weighty = 0;
			        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
			        gridBagConstraints.anchor = java.awt.GridBagConstraints.NORTH;
			        singleRowViewContainterPanel.removeAll();
					singleRowViewContainterPanel.add(detailsPanel, gridBagConstraints);

					singleRowViewScrollPaneContainer.setVisible(true);
					rowsTableContainerPanel.setVisible(false);
					deselectButton.setVisible(deselect);
			} else {
				final boolean deselect = !getAndConditionText().equals("")
					&& rows.size() == 1;
				singleRowDetailsView = new ColumnsTable(this, true) {
					@Override
					protected boolean inTempClosure() {
						return rows.size() == 1 && BrowserContentPane.this.rowsClosure.tempClosure.size() > 1 && BrowserContentPane.this.rowsClosure.tempClosure.contains(rows.get(0));
					}
					@Override
					protected boolean isLobViewerEnabled() {
						return true;
					}
					@Override
					protected boolean isInSubset() {
						return isSingleRowInSubset();
					}
					@Override
					protected boolean isSubjectRow() {
						return isSingleRowSubject();
					}
				};
				if (additionalMouseAdapter != null) {
					singleRowDetailsView.addMouseListener(additionalMouseAdapter);
					singleRowDetailsView.addMouseMotionListener(additionalMouseAdapter);
				}
				singleRowDetailsView.addMouseListener(rowTableListener);
				singleRowDetailsView.addMouseListener(tempClosureListener);
				singleRowDetailsView.addMouseMotionListener(tempClosureListener);
				singleRowViewScrollPane.setViewportView(singleRowDetailsView);
			    JViewport columnHeader = singleRowViewScrollPane.getColumnHeader();
				if (columnHeader != null) {
					columnHeader.setVisible(false);
				}

				singleRowViewScrollPaneContainer.setVisible(true);
				rowsTableContainerPanel.setVisible(false);
				deselectButton.setVisible(deselect);
			}
			// for both kinds of single row view: the hint sits in their common header
			updateRowInSubsetLabel();
		}

		if (additionalMouseAdapter != null) {
			inplaceEditorTextField.addMouseListener(additionalMouseAdapter);
		    inplaceEditorTextField.addMouseMotionListener(additionalMouseAdapter);
		}
		inplaceEditorTextField.addMouseListener(tempClosureListener);
	    inplaceEditorTextField.addMouseMotionListener(tempClosureListener);
		
	    adjustRowTableColumnsWidth(bluePrint, columnConfig);

		if (sortColumnsCheckBox.isSelected()) {
			TableColumnModel cm = rowsTable.getColumnModel();
			Map<Object, String> cName = new HashMap<Object, String>();
			for (int a = 0; a < rowsTable.getColumnCount(); ++a) {
				cName.put(cm.getColumn(a).getHeaderValue(), columnNameFromColumnModel(cm, a).toString());
			}
			for (int a = 0; a < rowsTable.getColumnCount(); ++a) {
				for (int b = a + 1; b < rowsTable.getColumnCount(); ++b) {
					if (cName.get(cm.getColumn(a).getHeaderValue()).compareToIgnoreCase(cName.get(cm.getColumn(b).getHeaderValue())) > 0) {
						cm.moveColumn(b, a);
					}
				}
			}
		}

		rowsTable.setIntercellSpacing(new Dimension(0, 0));
		Set<BrowserContentPane> browserInClosure = new HashSet<BrowserContentPane>();
		for (Pair<BrowserContentPane, Row> rid: rowsClosure.currentClosure) {
			browserInClosure.add(rid.a);
		}
		updateRowsCountLabel(browserInClosure);

		final TableCellRenderer origRenderer = rowsTable.getTableHeader().getDefaultRenderer();
		rowsTable.getTableHeader().setDefaultRenderer(new TableCellRenderer() {
			@Override
			public Component getTableCellRendererComponent(JTable table, Object value, boolean isSelected,
					boolean hasFocus, int row, int column) {
				try {
					dontPaintSortIcon = ignoreSortKey || blockNumbersIgnored;
					int convertedColumnIndex = rowsTable.convertColumnIndexToModel(column);
					Color fg = pkColumns.contains(convertedColumnIndex) || (pkColumnsConsole.contains(convertedColumnIndex) /* && !fkColumnsConsole.contains(convertedColumnIndex) */) ? UIUtil.FG_PK :
						fkColumns.contains(convertedColumnIndex) || fkColumnsConsole.contains(convertedColumnIndex) ? UIUtil.FG_FK : null;
					Component render = origRenderer.getTableCellRendererComponent(table, value, isSelected, hasFocus, row, column);
					if (fg != null) {
						render.setForeground(fg);
					}
					return render;
				} finally {
					dontPaintSortIcon = false;
				}
			}
		});

		int nndr = noNonDistinctRows;
		if (noDistinctRows + noNonDistinctRows >= limit) {
			--nndr;
		}
		selectDistinctCheckBox.setVisible(nndr > 0);
		selectDistinctCheckBox.setText("distinct (-" + nndr + ")");
		String duplicates = nndr + (nndr == 1 ? " row" : " rows");
		selectDistinctCheckBox.setToolTipText(selectDistinctCheckBox.isSelected()
				? "<html>Each row is shown only once, although it belongs to several parent rows.<br>Without \"distinct\", such rows are shown once per parent row (" + duplicates + " more).</html>"
				: "<html>Rows belonging to several parent rows are shown once per parent row (" + duplicates + " more than with \"distinct\").<br>With \"distinct\", each row is shown only once.</html>");
		if (getParentBrowser() != null) {
			BrowserContentPane pBrowser = getParentBrowser().browserContentPane;
			if (pBrowser.selectDistinctCheckBox.isVisible() && !pBrowser.selectDistinctCheckBox.isSelected()) {
				if (selectDistinctCheckBox.isSelected()) {
					selectDistinctCheckBox.setVisible(false);
				}
			}
		}

		if (filterHeader != null) {
			if (rowsTable.getRowSorter() != null && rowsTable.getRowSorter().getViewRowCount() == 0) {
				filterHeader.setTable(null);
				filterHeader = null;
				adjustRowTableColumnsWidth(bluePrint, columnConfig);
			}
		}

		if (isTableFilterEnabled && !noFilter) {
			if (filterHeader == null) {
				filterHeader = new TableFilterHeader();
				filterHeader.setRowHeightDelta(2);
				filterHeader.setAutoChoices(AutoChoices.ENABLED);
				filterHeader.setTable(rowsTable);
				filterHeader.setMaxVisibleRows(20);
				try {
					for (int i = 0; i < rowsTable.getColumnCount(); ++i) {
						filterHeader.getFilterEditor(i).setChoicesComparator(new Comparator<Object>() {
							@SuppressWarnings("unchecked")
							@Override
							public int compare(Object o1, Object o2) {
								if (o1 instanceof TableModelItem) {
									o1 = ((TableModelItem) o1).value;
								}
								if (o2 instanceof TableModelItem) {
									o2 = ((TableModelItem) o2).value;
								}
								if (o1 == null && o2 == null) {
									return 0;
								}
								if (o1 == null) {
									return -1;
								}
								if (o2 == null) {
									return 1;
								}
								if (o1.getClass().equals(o2.getClass())) {
									if (o1 instanceof Comparable<?>) {
										return ((Comparable<Object>) o1).compareTo(o2);
									}
									return 0;
								}
								return o1.getClass().getName().compareTo(o2.getClass().getName());
							}
						});
					}
				}
				catch (Exception e) {
					// ignore
				}
			}
		} else {
			if (filterHeader != null) {
				filterHeader.setTable(null);
				filterHeader = null;
			}
		}

		isLimitExceeded = limitExceeded;
		isClosureLimitExceeded = closureLimitExceeded;
		fullTextSearchPanel.setLimitExceeded(limitExceeded);
	    appendClosure();
		if (tablePosition != null) {
			if (singleRowDetailsView != null) {
				singleRowDetailsView.scrollRectToVisible(tablePosition);
			}
			tablePosition = null;
		}
	}

	/**
	 * Updates the row count label based on the current number of loaded rows.
	 *
	 * @param browserInClosure the set of browsers currently in the closure
	 */
	public void updateRowsCountLabel(Set<BrowserContentPane> browserInClosure) {
		int limit = lastLimit;
		boolean limitExceeded = lastLimitExceeded;
		boolean closureLimitExceeded = lastClosureLimitExceeded;

		int size = rows.size();
		if (size > limit) {
			size = limit;
		}
		rowsCount.setText((limitExceeded ? " more than " : " ") + size + " row" + (size != 1 ? "s" : ""));
		RowBrowser theParentWithExceededLimit = parentWithExceededLimit();
		boolean cle = closureLimitExceeded;
		boolean cleRelevant = true;
//		if (theParentWithExceededLimit != null && theParentWithExceededLimit.browserContentPane.isClosureLimitExceeded) {
//			cle = true;
//		}
		if (rowsClosure.parentPath.contains(this) || rowsClosure.currentClosureRowIDs.isEmpty()) {
			cleRelevant = false;
		} else if (getParentBrowser() != null) {
			BrowserContentPane parent = getParentBrowser().browserContentPane;
			if (!browserInClosure.contains(parent)) {
				cleRelevant = false;
			}
		}
		// a browser is joined against the rows its parent has loaded, so a limit further up can
		// leave it empty although its own query would find something
		boolean emptyDueToLimitAbove = size == 0 && !limitExceeded && theParentWithExceededLimit != null;
		boolean bold = false;
		if (limitExceeded || theParentWithExceededLimit != null) {
			if (emptyDueToLimitAbove) {
				// " 0 rows" alone would read as "there is nothing", which is not what happened here
				// the browser that cut the rows is an ancestor, which the Data Browser places to the left
				rowsCount.setText(" 0 rows, row limit exceeded to the left");
			} else {
				// no width check: a truncated hint still beats a silently missing one, and the
				// tool tip carries the full wording anyway
				rowsCount.setText(rowsCount.getText() + " (limited)");
			}
			if (cle || !cleRelevant || emptyDueToLimitAbove) {
				rowsCount.setForeground(Colors.Color_255_0_0);
				bold = true;
			} else {
				rowsCount.setForeground(Colors.Color_140_0_0);
			}
		} else {
			rowsCount.setForeground(new JLabel().getForeground());
		}
		if (bold) {
			rowsCount.setFont(rowsCount.getFont().deriveFont(rowsCount.getFont().getStyle() | Font.BOLD));
		} else {
			rowsCount.setFont(rowsCount.getFont().deriveFont(rowsCount.getFont().getStyle() & ~Font.BOLD));
		}

		if (emptyDueToLimitAbove) {
			rowsCount.setToolTipText("empty because " + theParentWithExceededLimit.getTitle() + " exceeded row limit"
					+ " - the limit of " + theParentWithExceededLimit.getTitle() + " can be raised there");
		} else if (cle && cleRelevant) {
			rowsCount.setToolTipText("row selection incomplete");
		} else if (!limitExceeded && theParentWithExceededLimit != null) {
			rowsCount.setToolTipText("potentially incomplete because " + theParentWithExceededLimit.getTitle() + " exceeded row limit"
					+ " - the limit of " + theParentWithExceededLimit.getTitle() + " can be raised there");
		} else {
			rowsCount.setToolTipText(rowsCount.getText().trim());
		}

		// the limit can always be changed, in both directions: also lowered, and also when the
		// rows fit or a browser further left is the one that cut them
		if (!UIUtil.plaf.isFlat) {
			rowsCount.setBorder(new javax.swing.border.SoftBevelBorder(javax.swing.border.BevelBorder.RAISED));
		}
		rowsCount.setIcon(dropDownIcon);
		if (!rowsCountHasListener) {
			rowsCountHasListener = true;
			rowsCount.addMouseListener(new java.awt.event.MouseAdapter() {
					private JPopupMenu popup;
					private boolean in = false;

					@Override
					public void mousePressed(MouseEvent e) {
						loadButton.grabFocus();
						UIUtil.invokeLater(new Runnable() {
							@Override
							public void run() {
								popup = new JPopupMenu();
								JMenuItem title = new JMenuItem("row limit");
								title.setEnabled(false);
								popup.add(title);
								popup.add(new JSeparator());
								// read now, not when the label was updated: a limit chosen meanwhile counts
								int currentLimit = getOwnReloadLimit();
								for (Integer l: DataBrowser.ROW_LIMITS) {
									if (l == currentLimit) {
										JCheckBoxMenuItem item = new JCheckBoxMenuItem(l.toString(), true);
										// ticking it again must not untick it, and there is nothing to reload
										item.addActionListener(ev -> item.setSelected(true));
										popup.add(item);
										continue;
									}
									JMenuItem item = new JMenuItem(l.toString());
									if (l > currentLimit) {
										// higher limits stand out: they are the way to the rows that are missing
										item.setFont(item.getFont().deriveFont(item.getFont().getStyle() | Font.BOLD));
										if (lastLimitExceeded) {
											item.setToolTipText("loads more rows");
										}
									}
									item.addActionListener(new ActionListener() {
										@Override
										public void actionPerformed(ActionEvent e) {
											setOwnReloadLimit(l);
										}
									});
									popup.add(item);
								}
								updateBorder();
								popup.addPropertyChangeListener("visible", new PropertyChangeListener() {
									@Override
									public void propertyChange(PropertyChangeEvent evt) {
										if (Boolean.FALSE.equals(evt.getNewValue())) {
											popup = null;
											updateBorder();
										}
									}
								});
								UIUtil.showPopup(rowsCount, 0, rowsCount.getHeight(), popup);
							}
						});
					}

					@Override
					public void mouseEntered(java.awt.event.MouseEvent evt) {
						in = true;
						updateBorder();
					}

					@Override
					public void mouseExited(java.awt.event.MouseEvent evt) {
						in = false;
						updateBorder();
					}

					private void updateBorder() {
						if (UIUtil.plaf.isFlat) {
							rowsCount.setBackground(popup != null? UIUtil.BG_FLATSELECTED : in? UIUtil.BG_FLATMOUSEOVER : null);
						} else {
							rowsCount.setBorder(new javax.swing.border.SoftBevelBorder((in || popup != null) ? javax.swing.border.BevelBorder.LOWERED
								: javax.swing.border.BevelBorder.RAISED));
						}
					}
				});
		}
	}

	private boolean rowsCountHasListener = false;

	private int getDefaultSortColumn() {
		if (table == null || table instanceof SqlStatementTable || getQueryBuilderDialog() == null /* SQL Console */) {
			return -1;
		}
		if (association != null && association.isInsertDestinationBeforeSource()) {
			return -1;
		}
		if (table.primaryKey.getColumns() != null && table.primaryKey.getColumns().size() > 0) {
			Column pk = table.primaryKey.getColumns().get(0);
			for (int i = 0; i < table.getColumns().size(); ++i) {
				if (table.getColumns().get(i).equals(pk)) {
					return i;
				}
			}
		}
		return 0;
	}

	private TableFilterHeader filterHeader;

	protected Row createRowWithNewID(Row theRow, Table type) {
		CellContentConverter cellContentConverter = new CellContentConverter(null, session, session.dbms);
		String rowId = "";
		PrimaryKey primaryKeys = type.primaryKey;
		for (Column pkColumn : primaryKeys.getColumns()) {
			List<Column> cols = type.getColumns();
			int colSize = cols.size();
			for (int i = 0; i < colSize; ++i) {
				Column column = cols.get(i);
				if (column != null && pkColumn.name.equals(column.name)) {
					if (rowId.length() > 0) {
						rowId += " and ";
					}
					rowId += pkColumn.name + "=" + cellContentConverter.toSql(theRow.values[i]);
					break;
				}
			}
		}
		return new Row(rowId, theRow.primaryKey, theRow.values);
	}

	public LinkedHashMap<Integer, Integer> lastColumnConfig;
	public LinkedHashMap<Integer, Integer> userColumnConfig;
	
	/**
	 * Adjusts the column widths of the rows table.
	 *
	 * @param bluePrint_ blueprint column widths to use as a reference, or {@code null}
	 * @param columnConfig user-defined column configuration, or {@code null}
	 */
	public void adjustRowTableColumnsWidth(LinkedHashMap<Integer, Integer> bluePrint_, LinkedHashMap<Integer, Integer> columnConfig) {
		if (columnConfig == null) {
			lastColumnConfig = null;
			userColumnConfig = null;
		}
		if (userColumnConfig == null) {
			if (lastColumnConfig != null && columnConfig != null) {
				if (columnConfig.size() == rowsTable.getColumnCount() && !columnConfig.equals(lastColumnConfig) && (rowsTable.getRowCount() > 0 || getQueryBuilderDialog() == null)) {
					userColumnConfig = columnConfig;
				}
			}
		}

		if (userColumnConfig != null) {
			for (int i = 0; i < rowsTable.getColumnCount(); i++) {
				TableColumn column = rowsTable.getColumnModel().getColumn(i);
				column.setPreferredWidth(userColumnConfig.get(i));
			}
			int i = 0;
			for (Entry<Integer, Integer> e: userColumnConfig.entrySet()) {
				for (int j = 0; j < rowsTable.getColumnCount(); j++) {
					if (rowsTable.getColumnModel().getColumn(j).getModelIndex() == e.getKey()) {
						rowsTable.getColumnModel().moveColumn(j, i++);
						break;
					}
				}
			}
			return;
		}
		
		DefaultTableModel dtm = (DefaultTableModel) rowsTable.getModel();
		int MAXLINES = 400;
		if (rowsTable.getColumnCount() > 0) {
			MAXLINES = Math.max(10 * MAXLINES / rowsTable.getColumnCount(), 10);
		}
		int MAXCELLS = 12000;
		int numCells = 0;
		DefaultTableCellRenderer defaultTableCellRenderer = new DefaultTableCellRenderer();
		int minTotalWidth = (int) (Desktop.BROWSERTABLE_DEFAULT_WIDTH * getLayoutFactor()) - 18;
		int totalWidth = 0;
		final int maxColumnWidth = 300;

		measuringColumnWidths = true;
		try {
		for (int i = 0; i < rowsTable.getColumnCount(); i++) {
			TableColumn column = rowsTable.getColumnModel().getColumn(i);
			int width = minTotalWidth / rowsTable.getColumnCount();

			Component comp = defaultTableCellRenderer.getTableCellRendererComponent(rowsTable, column.getHeaderValue(), false, false, 0, i);
			int pw = comp.getPreferredSize().width + 16
					+ 16; // Searchbutton
//			if (pw < 100) {
//				pw = (pw * 110) / 100 + 2;
//			}
			width = Math.min(Math.max(width, pw), 160);

			int line = 0;
			for (; line < rowsTable.getRowCount(); ++line) {
				comp = rowsTable.getCellRenderer(line, i).getTableCellRendererComponent(rowsTable, dtm.getValueAt(line, i), false, false, line, i);
				width = Math.max(width, comp.getPreferredSize().width + 8);
				if (line > MAXLINES) {
					break;
				}
				if (++numCells > MAXCELLS) {
					break;
				}
			}
			Object maxValue = null;
			int maxValueLength = 0;
			for (; line < rowsTable.getRowCount(); ++line) {
				Object value = dtm.getValueAt(line, i);
				if (value != null) {
					int valueLength = value.toString().length();
					if (maxValue == null || maxValueLength < valueLength) {
						maxValue = value;
						maxValueLength = valueLength;
					}
				}
				if (line > 4 * MAXLINES) {
					break;
				}
			}
			if (maxValue != null) {
				comp = rowsTable.getCellRenderer(line, i).getTableCellRendererComponent(rowsTable, maxValue, false, false, line, i);
				int maxValueWidth = comp.getPreferredSize().width + 16;
				if (maxValueWidth > width) {
					width = maxValueWidth;
				}
			}

			column.setPreferredWidth(width);
			totalWidth += width;
			if (i == rowsTable.getColumnCount() - 1) {
				if (totalWidth < minTotalWidth) {
					width = width + minTotalWidth - totalWidth;
				}
			}
			column.setPreferredWidth(Math.min(maxColumnWidth, width));
		}
		} finally {
			measuringColumnWidths = false;
		}

		lastColumnConfig = new LinkedHashMap<>();
		for (int i = 0; i < rowsTable.getColumnCount(); i++) {
			TableColumn column = rowsTable.getColumnModel().getColumn(i);
			lastColumnConfig.put(column.getModelIndex(), column.getPreferredWidth());
		};
	}

	/**
	 * This method is called from within the constructor to initialize the form.
	 * WARNING: Do NOT modify this code. The content of this method is always
	 * regenerated by the Form Editor.
	 */
	// <editor-fold defaultstate="collapsed"
	// <editor-fold defaultstate="collapsed"
    // <editor-fold defaultstate="collapsed" desc="Generated Code">//GEN-BEGIN:initComponents
    private void initComponents() {
        java.awt.GridBagConstraints gridBagConstraints;

        andCondition = new javax.swing.JComboBox();
        openEditorLabel = new javax.swing.JLabel();
        openEditorButton = new javax.swing.JToggleButton();
        pendingNonpendingPanel = new javax.swing.JPanel();
        cardPanel = new javax.swing.JPanel();
        tablePanel = new javax.swing.JPanel();
        jLayeredPane1 = new javax.swing.JLayeredPane();
        statusPanel = new javax.swing.JPanel();
        sortColumnsCheckBox = new javax.swing.JCheckBox();
        rowsCount = new javax.swing.JLabel();
        selectDistinctCheckBox = new javax.swing.JCheckBox();
        sortColumnsPanel = new javax.swing.JPanel();
        sortColumnsLabel = new javax.swing.JLabel();
        findColumnsPanel = new javax.swing.JPanel();
        findColumnsLabel = new javax.swing.JLabel();
        statusStrutLabel = new javax.swing.JLabel();
        hAlignButtonPanel = new javax.swing.JPanel();
        hAlignButtonLabel = new javax.swing.JLabel();
        loadingPanel = new javax.swing.JPanel();
        jPanel1 = new javax.swing.JPanel();
        cancelLoadButton = new javax.swing.JButton();
        jLabel2 = new javax.swing.JLabel();
        jPanel13 = new javax.swing.JPanel();
        loadingCauseLabel = new javax.swing.JLabel();
        loadingLabel = new javax.swing.JLabel();
        loadingTitelPanel = new javax.swing.JPanel();
        jPanel2 = new javax.swing.JPanel();
        rowsTableContainerPanel = new javax.swing.JPanel();
        jLayeredPane2 = new javax.swing.JLayeredPane();
        rowsTableScrollPane = new javax.swing.JScrollPane();
        rowsTable = new javax.swing.JTable();
        noRowsFoundPanel = new javax.swing.JPanel();
        jLabel9 = new javax.swing.JLabel();
        removeConditionButton = new javax.swing.JButton();
        rowsCountTabPanel = new javax.swing.JPanel();
        fullTextSearchContainerPanel = new javax.swing.JPanel();
        singleRowViewScrollPaneContainer = new javax.swing.JPanel();
        singleRowViewScrollPane = new javax.swing.JScrollPane();
        singleRowViewScrollContentPanel = new javax.swing.JPanel();
        singleRowViewContainterPanel = new javax.swing.JPanel();
        jPanel12 = new javax.swing.JPanel();
        jPanel11 = new javax.swing.JPanel();
        jLabel7 = new javax.swing.JLabel();
        deselectButton = new javax.swing.JButton();
        jPanel5 = new javax.swing.JPanel();
        errorLabel = new javax.swing.JLabel();
        errorDetailsButton = new javax.swing.JButton();
        jScrollPane2 = new javax.swing.JScrollPane();
        errorMessageTextArea = new javax.swing.JTextArea();
        jPanel4 = new javax.swing.JPanel();
        jLabel8 = new javax.swing.JLabel();
        jPanel8 = new javax.swing.JPanel();
        jLabel11 = new javax.swing.JLabel();
        menuPanel = new javax.swing.JPanel();
        jToolBar1 = new javax.swing.JToolBar();
        conditionEditorButton = new javax.swing.JToggleButton();
        jPanel7 = new javax.swing.JPanel();
        jToolBar2 = new javax.swing.JToolBar();
        loadButton = new javax.swing.JButton();
        onPanel = new javax.swing.JPanel();
        on = new javax.swing.JLabel();
        jPanel10 = new javax.swing.JPanel();
        from = new javax.swing.JLabel();
        jPanel15 = new javax.swing.JPanel();
        jLabel10 = new javax.swing.JLabel();
        joinPanel = new javax.swing.JPanel();
        join = new javax.swing.JLabel();
        joinPanel1 = new javax.swing.JPanel();
        jLabel12 = new javax.swing.JLabel();
        jLabel1 = new javax.swing.JLabel();
        onLabel = new javax.swing.JLabel();
        jLabel3 = new javax.swing.JLabel();
        rrPanel = new javax.swing.JPanel();
        relatedRowsPanel = new javax.swing.JPanel();
        relatedRowsLabel = new javax.swing.JLabel();
        sqlPanel = new javax.swing.JPanel();
        sqlLabel1 = new javax.swing.JLabel();
        jPanel9 = new javax.swing.JPanel();
        jPanel14 = new javax.swing.JPanel();
        whereLabel = new javax.swing.JLabel();

        andCondition.setEditable(true);
        andCondition.setModel(new javax.swing.DefaultComboBoxModel(new String[] { "Item 1", "Item 2", "Item 3", "Item 4" }));

        openEditorLabel.setText(" And  ");

        openEditorButton.setText("Where");
        openEditorButton.setToolTipText("open SQL editor");

        setLayout(new java.awt.GridBagLayout());

        pendingNonpendingPanel.setLayout(new java.awt.CardLayout());

        cardPanel.setLayout(new java.awt.CardLayout());

        tablePanel.setLayout(new java.awt.GridBagLayout());

        jLayeredPane1.setLayout(new java.awt.GridBagLayout());

        statusPanel.setLayout(new java.awt.GridBagLayout());

        sortColumnsCheckBox.setText("Sort Columns   ");
        sortColumnsCheckBox.addActionListener(new java.awt.event.ActionListener() {
            public void actionPerformed(java.awt.event.ActionEvent evt) {
                sortColumnsCheckBoxActionPerformed(evt);
            }
        });
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 4;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.insets = new java.awt.Insets(0, 4, 0, 0);
        statusPanel.add(sortColumnsCheckBox, gridBagConstraints);

        rowsCount.setBackground(null);
        rowsCount.setText("jLabel3");
        rowsCount.setOpaque(true);
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.VERTICAL;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.insets = new java.awt.Insets(0, 2, 0, 0);
        statusPanel.add(rowsCount, gridBagConstraints);

        selectDistinctCheckBox.setSelected(true);
        selectDistinctCheckBox.setText("select distinct (-100 rows)");
        selectDistinctCheckBox.addActionListener(new java.awt.event.ActionListener() {
            public void actionPerformed(java.awt.event.ActionEvent evt) {
                selectDistinctCheckBoxActionPerformed(evt);
            }
        });
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 2;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.VERTICAL;
        statusPanel.add(selectDistinctCheckBox, gridBagConstraints);

        sortColumnsPanel.setBorder(new javax.swing.border.SoftBevelBorder(javax.swing.border.BevelBorder.RAISED));
        sortColumnsPanel.setLayout(new java.awt.GridBagLayout());

        sortColumnsLabel.setText("natural ");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.insets = new java.awt.Insets(0, 4, 0, 0);
        sortColumnsPanel.add(sortColumnsLabel, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 6;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.EAST;
        gridBagConstraints.insets = new java.awt.Insets(0, 0, 0, 2);
        statusPanel.add(sortColumnsPanel, gridBagConstraints);

        findColumnsPanel.setLayout(new java.awt.GridBagLayout());

        findColumnsLabel.setText("Find Columns");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.insets = new java.awt.Insets(0, 4, 0, 2);
        findColumnsPanel.add(findColumnsLabel, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 5;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.EAST;
        gridBagConstraints.insets = new java.awt.Insets(0, 0, 0, 2);
        statusPanel.add(findColumnsPanel, gridBagConstraints);

        statusStrutLabel.setText(" ");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 3;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.insets = new java.awt.Insets(2, 0, 2, 0);
        statusPanel.add(statusStrutLabel, gridBagConstraints);

        hAlignButtonPanel.setLayout(new java.awt.GridBagLayout());

        hAlignButtonLabel.setText("Find Columns");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.insets = new java.awt.Insets(1, 4, 1, 2);
        hAlignButtonPanel.add(hAlignButtonLabel, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 0;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.EAST;
        gridBagConstraints.insets = new java.awt.Insets(1, 0, 1, 2);
        statusPanel.add(hAlignButtonPanel, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 2;
        gridBagConstraints.fill = java.awt.GridBagConstraints.HORIZONTAL;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.SOUTH;
        jLayeredPane1.add(statusPanel, gridBagConstraints);

        loadingPanel.setOpaque(false);
        loadingPanel.setLayout(new java.awt.GridBagLayout());

        jPanel1.setBackground(/* Renaming also in *.form! */ Colors.Color_255_255_255_150);
        jPanel1.setLayout(new java.awt.GridBagLayout());

        cancelLoadButton.setText("Cancel");
        cancelLoadButton.addActionListener(new java.awt.event.ActionListener() {
            public void actionPerformed(java.awt.event.ActionEvent evt) {
                cancelLoadButtonActionPerformed(evt);
            }
        });
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 2;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        jPanel1.add(cancelLoadButton, gridBagConstraints);

        jLabel2.setText(" ");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 2;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.weightx = 1.0;
        jPanel1.add(jLabel2, gridBagConstraints);

        jPanel13.setOpaque(false);
        jPanel13.setLayout(new java.awt.GridBagLayout());

        loadingCauseLabel.setFont(loadingCauseLabel.getFont().deriveFont(loadingCauseLabel.getFont().getSize()+3f));
        loadingCauseLabel.setForeground(/* Renaming also in *.form! */ Colors.Color_141_16_16);
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 2;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        jPanel13.add(loadingCauseLabel, gridBagConstraints);

        loadingLabel.setFont(loadingLabel.getFont().deriveFont(loadingLabel.getFont().getStyle() | java.awt.Font.BOLD, loadingLabel.getFont().getSize()+3));
        loadingLabel.setForeground(/* Renaming also in *.form! */ Colors.Color_141_16_16);
        loadingLabel.setText("loading...     ");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        jPanel13.add(loadingLabel, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.EAST;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        gridBagConstraints.insets = new java.awt.Insets(8, 8, 8, 8);
        jPanel1.add(jPanel13, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        gridBagConstraints.insets = new java.awt.Insets(0, 1, 2, 1);
        loadingPanel.add(jPanel1, gridBagConstraints);

        loadingTitelPanel.setLayout(null);
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 0;
        loadingPanel.add(loadingTitelPanel, gridBagConstraints);

        jLayeredPane1.setLayer(loadingPanel, javax.swing.JLayeredPane.MODAL_LAYER);
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.gridheight = 2;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        jLayeredPane1.add(loadingPanel, gridBagConstraints);

        jPanel2.setLayout(new java.awt.GridBagLayout());

        rowsTableContainerPanel.setLayout(new java.awt.GridBagLayout());

        jLayeredPane2.setLayout(new java.awt.GridBagLayout());

        rowsTableScrollPane.setWheelScrollingEnabled(false);

        rowsTable.setAutoCreateRowSorter(true);
        rowsTable.setModel(new javax.swing.table.DefaultTableModel(
            new Object [][] {
                {null, null, null, null},
                {null, null, null, null},
                {null, null, null, null},
                {null, null, null, null}
            },
            new String [] {
                "Title 1", "Title 2", "Title 3", "Title 4"
            }
        ));
        rowsTable.setAutoResizeMode(javax.swing.JTable.AUTO_RESIZE_OFF);
        rowsTableScrollPane.setViewportView(rowsTable);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        jLayeredPane2.add(rowsTableScrollPane, gridBagConstraints);

        noRowsFoundPanel.setOpaque(false);
        noRowsFoundPanel.setLayout(new java.awt.GridBagLayout());

        jLabel9.setText("No rows found.");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.SOUTH;
        gridBagConstraints.weighty = 1.0;
        noRowsFoundPanel.add(jLabel9, gridBagConstraints);

        removeConditionButton.setText("Remove condition");
        removeConditionButton.addActionListener(new java.awt.event.ActionListener() {
            public void actionPerformed(java.awt.event.ActionEvent evt) {
                removeConditionButtonActionPerformed(evt);
            }
        });
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 2;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.NORTH;
        gridBagConstraints.weighty = 1.0;
        noRowsFoundPanel.add(removeConditionButton, gridBagConstraints);

        jLayeredPane2.setLayer(noRowsFoundPanel, javax.swing.JLayeredPane.PALETTE_LAYER);
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        jLayeredPane2.add(noRowsFoundPanel, gridBagConstraints);

        rowsCountTabPanel.setLayout(new java.awt.GridBagLayout());

        fullTextSearchContainerPanel.setLayout(new javax.swing.BoxLayout(fullTextSearchContainerPanel, javax.swing.BoxLayout.LINE_AXIS));
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.HORIZONTAL;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
        gridBagConstraints.weightx = 1.0;
        rowsCountTabPanel.add(fullTextSearchContainerPanel, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 2;
        gridBagConstraints.fill = java.awt.GridBagConstraints.HORIZONTAL;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
        gridBagConstraints.weightx = 1.0;
        jLayeredPane2.add(rowsCountTabPanel, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        rowsTableContainerPanel.add(jLayeredPane2, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        jPanel2.add(rowsTableContainerPanel, gridBagConstraints);

        singleRowViewScrollPaneContainer.setLayout(new java.awt.GridBagLayout());

        singleRowViewScrollPane.setWheelScrollingEnabled(false);

        singleRowViewScrollContentPanel.setLayout(new java.awt.GridBagLayout());

        singleRowViewContainterPanel.setBackground(/* Renaming also in *.form! */ Colors.Color_255_255_255);
        singleRowViewContainterPanel.setBorder(new javax.swing.border.LineBorder(java.awt.Color.gray, 1, true));
        singleRowViewContainterPanel.setLayout(new java.awt.GridBagLayout());
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.gridwidth = 2;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.NORTH;
        gridBagConstraints.weightx = 1.0;
        singleRowViewScrollContentPanel.add(singleRowViewContainterPanel, gridBagConstraints);
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 4;
        gridBagConstraints.weighty = 1.0;
        singleRowViewScrollContentPanel.add(jPanel12, gridBagConstraints);

        singleRowViewScrollPane.setViewportView(singleRowViewScrollContentPanel);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.gridwidth = 2;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        singleRowViewScrollPaneContainer.add(singleRowViewScrollPane, gridBagConstraints);

        jPanel11.setBackground(/* Renaming also in *.form! */ Colors.Color_228_228_232);
        jPanel11.setLayout(new java.awt.GridBagLayout());

        jLabel7.setBackground(/* Renaming also in *.form! */ Colors.Color_200_200_200);
        jLabel7.setForeground(/* Renaming also in *.form! */ Colors.Color_0_0_1);
        jLabel7.setText(" Single Row Details ");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 0;
        gridBagConstraints.fill = java.awt.GridBagConstraints.VERTICAL;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.SOUTHWEST;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.insets = new java.awt.Insets(2, 2, 0, 2);
        jPanel11.add(jLabel7, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 0;
        gridBagConstraints.fill = java.awt.GridBagConstraints.VERTICAL;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
        singleRowViewScrollPaneContainer.add(jPanel11, gridBagConstraints);

        deselectButton.setText("Deselect Row");
        deselectButton.setFocusable(false);
        deselectButton.addActionListener(new java.awt.event.ActionListener() {
            public void actionPerformed(java.awt.event.ActionEvent evt) {
                deselectButtonActionPerformed(evt);
            }
        });
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 2;
        gridBagConstraints.gridy = 0;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.NORTHEAST;
        singleRowViewScrollPaneContainer.add(deselectButton, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        jPanel2.add(singleRowViewScrollPaneContainer, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        jLayeredPane1.add(jPanel2, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        tablePanel.add(jLayeredPane1, gridBagConstraints);

        cardPanel.add(tablePanel, "table");

        jPanel5.setLayout(new java.awt.GridBagLayout());

        errorLabel.setForeground(/* Renaming also in *.form! */ Colors.Color_141_16_16);
        errorLabel.setText("Error");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.NORTHWEST;
        gridBagConstraints.weighty = 1.0;
        gridBagConstraints.insets = new java.awt.Insets(8, 8, 8, 8);
        jPanel5.add(errorLabel, gridBagConstraints);

        errorDetailsButton.setText("Details...");
        errorDetailsButton.addActionListener(new java.awt.event.ActionListener() {
            public void actionPerformed(java.awt.event.ActionEvent evt) {
                errorDetailsButtonActionPerformed(evt);
            }
        });
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 2;
        gridBagConstraints.gridy = 2;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.EAST;
        jPanel5.add(errorDetailsButton, gridBagConstraints);

        jScrollPane2.setHorizontalScrollBarPolicy(javax.swing.ScrollPaneConstants.HORIZONTAL_SCROLLBAR_NEVER);

        errorMessageTextArea.setEditable(false);
        errorMessageTextArea.setColumns(20);
        errorMessageTextArea.setLineWrap(true);
        errorMessageTextArea.setWrapStyleWord(true);
        jScrollPane2.setViewportView(errorMessageTextArea);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 2;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.weightx = 1.0;
        jPanel5.add(jScrollPane2, gridBagConstraints);

        cardPanel.add(jPanel5, "error");

        jPanel4.setLayout(new java.awt.GridBagLayout());

        jLabel8.setFont(jLabel8.getFont().deriveFont(jLabel8.getFont().getStyle() | java.awt.Font.BOLD, jLabel8.getFont().getSize()+3));
        jLabel8.setForeground(/* Renaming also in *.form! */ Colors.Color_141_16_16);
        jLabel8.setText("Cancelled");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.NORTHWEST;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        gridBagConstraints.insets = new java.awt.Insets(8, 8, 8, 0);
        jPanel4.add(jLabel8, gridBagConstraints);

        cardPanel.add(jPanel4, "cancelled");

        pendingNonpendingPanel.add(cardPanel, "nonpending");

        jPanel8.setLayout(new java.awt.GridBagLayout());

        jLabel11.setFont(jLabel11.getFont().deriveFont(jLabel11.getFont().getStyle() | java.awt.Font.BOLD, jLabel11.getFont().getSize()+3));
        jLabel11.setForeground(/* Renaming also in *.form! */ Colors.Color_141_16_16);
        jLabel11.setText("pending...");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.NORTHWEST;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        gridBagConstraints.insets = new java.awt.Insets(8, 8, 8, 0);
        jPanel8.add(jLabel11, gridBagConstraints);

        pendingNonpendingPanel.add(jPanel8, "pending");

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 2;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        add(pendingNonpendingPanel, gridBagConstraints);

        menuPanel.setLayout(new java.awt.GridBagLayout());

        jToolBar1.setRollover(true);

        conditionEditorButton.setText("tb");
        conditionEditorButton.setToolTipText("Open Condition Editor");
        conditionEditorButton.setFocusable(false);
        conditionEditorButton.setHorizontalTextPosition(javax.swing.SwingConstants.CENTER);
        conditionEditorButton.setVerticalTextPosition(javax.swing.SwingConstants.BOTTOM);
        conditionEditorButton.addActionListener(new java.awt.event.ActionListener() {
            public void actionPerformed(java.awt.event.ActionEvent evt) {
                conditionEditorButtonActionPerformed(evt);
            }
        });
        jToolBar1.add(conditionEditorButton);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 3;
        gridBagConstraints.gridy = 8;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        menuPanel.add(jToolBar1, gridBagConstraints);

        jPanel7.setLayout(new java.awt.GridBagLayout());

        jToolBar2.setRollover(true);

        loadButton.setText("Reload ");
        loadButton.setToolTipText("Reload Rows");
        loadButton.setFocusable(false);
        loadButton.setHorizontalTextPosition(javax.swing.SwingConstants.CENTER);
        loadButton.setVerticalTextPosition(javax.swing.SwingConstants.BOTTOM);
        loadButton.addActionListener(new java.awt.event.ActionListener() {
            public void actionPerformed(java.awt.event.ActionEvent evt) {
                loadButtonActionPerformed(evt);
            }
        });
        jToolBar2.add(loadButton);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 2;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.insets = new java.awt.Insets(0, 0, 0, 2);
        jPanel7.add(jToolBar2, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 4;
        gridBagConstraints.gridy = 8;
        gridBagConstraints.gridwidth = 6;
        gridBagConstraints.fill = java.awt.GridBagConstraints.HORIZONTAL;
        menuPanel.add(jPanel7, gridBagConstraints);

        onPanel.setMinimumSize(new java.awt.Dimension(66, 17));
        onPanel.setLayout(new java.awt.BorderLayout());

        on.setFont(on.getFont().deriveFont(on.getFont().getStyle() | java.awt.Font.BOLD));
        on.setText("jLabel3");
        on.setRequestFocusEnabled(false);
        onPanel.add(on, java.awt.BorderLayout.CENTER);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 4;
        gridBagConstraints.gridy = 6;
        gridBagConstraints.gridwidth = 2;
        gridBagConstraints.fill = java.awt.GridBagConstraints.HORIZONTAL;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
        gridBagConstraints.weighty = 1.0;
        gridBagConstraints.insets = new java.awt.Insets(1, 0, 0, 0);
        menuPanel.add(onPanel, gridBagConstraints);

        jPanel10.setMinimumSize(new java.awt.Dimension(66, 17));
        jPanel10.setLayout(new java.awt.GridBagLayout());

        from.setBackground(new java.awt.Color(51, 255, 0));
        from.setFont(from.getFont().deriveFont(from.getFont().getStyle() | java.awt.Font.BOLD));
        from.setText("jLabel3");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
        gridBagConstraints.weightx = 1.0;
        jPanel10.add(from, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 4;
        gridBagConstraints.gridy = 4;
        gridBagConstraints.fill = java.awt.GridBagConstraints.HORIZONTAL;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
        gridBagConstraints.weighty = 1.0;
        menuPanel.add(jPanel10, gridBagConstraints);

        jPanel15.setMinimumSize(new java.awt.Dimension(66, 17));
        jPanel15.setLayout(new java.awt.GridBagLayout());

        jLabel10.setHorizontalAlignment(javax.swing.SwingConstants.LEFT);
        jLabel10.setText(" as A");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 2;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.HORIZONTAL;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.insets = new java.awt.Insets(0, 8, 0, 0);
        jPanel15.add(jLabel10, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 5;
        gridBagConstraints.gridy = 4;
        gridBagConstraints.fill = java.awt.GridBagConstraints.HORIZONTAL;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        menuPanel.add(jPanel15, gridBagConstraints);

        joinPanel.setMinimumSize(new java.awt.Dimension(66, 17));
        joinPanel.setLayout(new java.awt.GridBagLayout());

        join.setBackground(new java.awt.Color(51, 255, 0));
        join.setFont(join.getFont().deriveFont(join.getFont().getStyle() | java.awt.Font.BOLD));
        join.setText("jLabel3");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
        gridBagConstraints.weightx = 1.0;
        joinPanel.add(join, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 4;
        gridBagConstraints.gridy = 5;
        gridBagConstraints.fill = java.awt.GridBagConstraints.HORIZONTAL;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
        gridBagConstraints.weighty = 1.0;
        gridBagConstraints.insets = new java.awt.Insets(1, 0, 0, 0);
        menuPanel.add(joinPanel, gridBagConstraints);

        joinPanel1.setMinimumSize(new java.awt.Dimension(66, 17));
        joinPanel1.setLayout(new java.awt.GridBagLayout());

        jLabel12.setText(" as B  ");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 2;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.HORIZONTAL;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.insets = new java.awt.Insets(0, 8, 0, 0);
        joinPanel1.add(jLabel12, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 5;
        gridBagConstraints.gridy = 5;
        gridBagConstraints.fill = java.awt.GridBagConstraints.HORIZONTAL;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        gridBagConstraints.insets = new java.awt.Insets(1, 0, 0, 0);
        menuPanel.add(joinPanel1, gridBagConstraints);

        jLabel1.setText(" Join ");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 2;
        gridBagConstraints.gridy = 5;
        gridBagConstraints.gridwidth = 2;
        gridBagConstraints.fill = java.awt.GridBagConstraints.HORIZONTAL;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
        gridBagConstraints.weighty = 1.0;
        gridBagConstraints.insets = new java.awt.Insets(1, 0, 0, 0);
        menuPanel.add(jLabel1, gridBagConstraints);

        onLabel.setText(" on ");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 2;
        gridBagConstraints.gridy = 6;
        gridBagConstraints.gridwidth = 2;
        gridBagConstraints.fill = java.awt.GridBagConstraints.HORIZONTAL;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
        gridBagConstraints.weighty = 1.0;
        gridBagConstraints.insets = new java.awt.Insets(1, 0, 0, 0);
        menuPanel.add(onLabel, gridBagConstraints);

        jLabel3.setText(" From ");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 2;
        gridBagConstraints.gridy = 4;
        gridBagConstraints.gridwidth = 2;
        gridBagConstraints.fill = java.awt.GridBagConstraints.HORIZONTAL;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
        gridBagConstraints.weighty = 1.0;
        menuPanel.add(jLabel3, gridBagConstraints);

        rrPanel.setLayout(new java.awt.GridBagLayout());

        relatedRowsPanel.setBackground(/* Renaming also in *.form! */ Colors.Color_224_240_255);
        relatedRowsPanel.setBorder(new javax.swing.border.SoftBevelBorder(javax.swing.border.BevelBorder.RAISED));
        relatedRowsPanel.setLayout(new java.awt.GridBagLayout());

        relatedRowsLabel.setBackground(/* Renaming also in *.form! */ Colors.Color_224_240_255);
        relatedRowsLabel.setText("Related Rows  ");
        relatedRowsLabel.setOpaque(true);
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.weightx = 1.0;
        gridBagConstraints.weighty = 1.0;
        gridBagConstraints.insets = new java.awt.Insets(2, 3, 2, 3);
        relatedRowsPanel.add(relatedRowsLabel, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 7;
        gridBagConstraints.gridy = 4;
        gridBagConstraints.gridwidth = 2;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.EAST;
        gridBagConstraints.weighty = 1.0;
        gridBagConstraints.insets = new java.awt.Insets(2, 0, 0, 0);
        rrPanel.add(relatedRowsPanel, gridBagConstraints);

        sqlPanel.setBackground(/* Renaming also in *.form! */ Colors.Color_255_243_218);
        sqlPanel.setBorder(new javax.swing.border.SoftBevelBorder(javax.swing.border.BevelBorder.RAISED));
        sqlPanel.setLayout(new java.awt.GridBagLayout());

        sqlLabel1.setForeground(/* Renaming also in *.form! */ Colors.Color_0_0_1);
        sqlLabel1.setText("Menu  ");
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.insets = new java.awt.Insets(2, 3, 2, 3);
        sqlPanel.add(sqlLabel1, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 8;
        gridBagConstraints.gridy = 5;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.NORTHEAST;
        gridBagConstraints.insets = new java.awt.Insets(0, 0, 2, 0);
        rrPanel.add(sqlPanel, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 7;
        gridBagConstraints.gridy = 4;
        gridBagConstraints.gridwidth = 2;
        gridBagConstraints.gridheight = 3;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.NORTH;
        gridBagConstraints.insets = new java.awt.Insets(0, 0, 0, 2);
        menuPanel.add(rrPanel, gridBagConstraints);

        jPanel9.setLayout(new java.awt.GridBagLayout());
        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 5;
        gridBagConstraints.gridy = 5;
        gridBagConstraints.gridwidth = 2;
        gridBagConstraints.anchor = java.awt.GridBagConstraints.WEST;
        gridBagConstraints.insets = new java.awt.Insets(0, 8, 0, 0);
        menuPanel.add(jPanel9, gridBagConstraints);

        jPanel14.setLayout(new java.awt.GridBagLayout());

        whereLabel.setText(" Where  ");
        jPanel14.add(whereLabel, new java.awt.GridBagConstraints());

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 2;
        gridBagConstraints.gridy = 8;
        menuPanel.add(jPanel14, gridBagConstraints);

        gridBagConstraints = new java.awt.GridBagConstraints();
        gridBagConstraints.gridx = 1;
        gridBagConstraints.gridy = 1;
        gridBagConstraints.fill = java.awt.GridBagConstraints.BOTH;
        add(menuPanel, gridBagConstraints);
    }// </editor-fold>//GEN-END:initComponents

		private void cancelLoadButtonActionPerformed(java.awt.event.ActionEvent evt) {//GEN-FIRST:event_cancelLoadButtonActionPerformed
			cancelLoadJob(false);
			updateMode("cancelled", null);
		}//GEN-LAST:event_cancelLoadButtonActionPerformed

		private void selectDistinctCheckBoxActionPerformed(java.awt.event.ActionEvent evt) {//GEN-FIRST:event_selectDistinctCheckBoxActionPerformed
			reloadRows();
		}//GEN-LAST:event_selectDistinctCheckBoxActionPerformed

    private void sortColumnsCheckBoxActionPerformed(java.awt.event.ActionEvent evt) {//GEN-FIRST:event_sortColumnsCheckBoxActionPerformed
        updateTableModel();
    }//GEN-LAST:event_sortColumnsCheckBoxActionPerformed

    private void deselectButtonActionPerformed(java.awt.event.ActionEvent evt) {//GEN-FIRST:event_deselectButtonActionPerformed
    	andCondition.setSelectedItem("");
    }//GEN-LAST:event_deselectButtonActionPerformed

    private void removeConditionButtonActionPerformed(java.awt.event.ActionEvent evt) {//GEN-FIRST:event_removeConditionButtonActionPerformed
        andCondition.setSelectedItem("");
    }//GEN-LAST:event_removeConditionButtonActionPerformed

    private void errorDetailsButtonActionPerformed(java.awt.event.ActionEvent evt) {//GEN-FIRST:event_errorDetailsButtonActionPerformed
        UIUtil.showException(this, "Error", currentErrorDetail);
    }//GEN-LAST:event_errorDetailsButtonActionPerformed

    private void conditionEditorButtonActionPerformed(java.awt.event.ActionEvent evt) {//GEN-FIRST:event_conditionEditorButtonActionPerformed
        if (conditionEditorButton.isSelected()) {
        	Point p = new Point(0, conditionEditorButton.getHeight());
    		SwingUtilities.convertPointToScreen(p, conditionEditorButton);
        	openConditionEditor(p, -1, () -> conditionEditorButton.setSelected(false));
        }
    }//GEN-LAST:event_conditionEditorButtonActionPerformed

	private void loadButtonActionPerformed(java.awt.event.ActionEvent evt) {// GEN-FIRST:event_loadButtonActionPerformed
		if (System.currentTimeMillis() - lastReloadTS > 200) {
			reloadRows();
		}
	}// GEN-LAST:event_loadButtonActionPerformed

	private void limitBoxItemStateChanged(java.awt.event.ItemEvent evt) {// GEN-FIRST:event_limitBoxItemStateChanged
		if (evt.getStateChange() == ItemEvent.SELECTED) {
			reloadRows();
		}
	}// GEN-LAST:event_limitBoxItemStateChanged

	void openQueryBuilder(boolean openSQLConsole) {
		openQueryBuilder(openSQLConsole, null);
	}

	void openQueryBuilder(boolean openSQLConsole, String alternativeWhere) {
		QueryBuilderDialog.Relationship root = createQBRelations(true);
		if (root != null) {
			if (alternativeWhere != null) {
				root.whereClause = alternativeWhere;
			}
			root.selectColumns = true;
			getQueryBuilderDialog().buildQuery(table, root, dataModel, session, getMetaDataSource(), openSQLConsole);
		}
	}

    // Variables declaration - do not modify//GEN-BEGIN:variables
    javax.swing.JComboBox andCondition;
    private javax.swing.JButton cancelLoadButton;
    private javax.swing.JPanel cardPanel;
    private javax.swing.JToggleButton conditionEditorButton;
    private javax.swing.JButton deselectButton;
    private javax.swing.JButton errorDetailsButton;
    private javax.swing.JLabel errorLabel;
    private javax.swing.JTextArea errorMessageTextArea;
    public javax.swing.JLabel findColumnsLabel;
    public javax.swing.JPanel findColumnsPanel;
    private javax.swing.JLabel from;
    private javax.swing.JPanel fullTextSearchContainerPanel;
    public javax.swing.JLabel hAlignButtonLabel;
    public javax.swing.JPanel hAlignButtonPanel;
    private javax.swing.JLabel jLabel1;
    private javax.swing.JLabel jLabel10;
    private javax.swing.JLabel jLabel11;
    private javax.swing.JLabel jLabel12;
    private javax.swing.JLabel jLabel2;
    private javax.swing.JLabel jLabel3;
    private javax.swing.JLabel jLabel7;
    private javax.swing.JLabel jLabel8;
    private javax.swing.JLabel jLabel9;
    private javax.swing.JLayeredPane jLayeredPane1;
    private javax.swing.JLayeredPane jLayeredPane2;
    private javax.swing.JPanel jPanel1;
    private javax.swing.JPanel jPanel10;
    private javax.swing.JPanel jPanel11;
    private javax.swing.JPanel jPanel12;
    private javax.swing.JPanel jPanel13;
    private javax.swing.JPanel jPanel14;
    private javax.swing.JPanel jPanel15;
    private javax.swing.JPanel jPanel2;
    private javax.swing.JPanel jPanel4;
    private javax.swing.JPanel jPanel5;
    private javax.swing.JPanel jPanel7;
    private javax.swing.JPanel jPanel8;
    private javax.swing.JPanel jPanel9;
    private javax.swing.JScrollPane jScrollPane2;
    private javax.swing.JToolBar jToolBar1;
    private javax.swing.JToolBar jToolBar2;
    private javax.swing.JLabel join;
    private javax.swing.JPanel joinPanel;
    private javax.swing.JPanel joinPanel1;
    public javax.swing.JButton loadButton;
    private javax.swing.JLabel loadingCauseLabel;
    private javax.swing.JLabel loadingLabel;
    private javax.swing.JPanel loadingPanel;
    private javax.swing.JPanel loadingTitelPanel;
    javax.swing.JPanel menuPanel;
    private javax.swing.JPanel noRowsFoundPanel;
    private javax.swing.JLabel on;
    private javax.swing.JLabel onLabel;
    private javax.swing.JPanel onPanel;
    private javax.swing.JToggleButton openEditorButton;
    private javax.swing.JLabel openEditorLabel;
    private javax.swing.JPanel pendingNonpendingPanel;
    private javax.swing.JLabel relatedRowsLabel;
    javax.swing.JPanel relatedRowsPanel;
    private javax.swing.JButton removeConditionButton;
    public javax.swing.JLabel rowsCount;
    public javax.swing.JPanel rowsCountTabPanel;
    public javax.swing.JTable rowsTable;
    protected javax.swing.JPanel rowsTableContainerPanel;
    public javax.swing.JScrollPane rowsTableScrollPane;
    private javax.swing.JPanel rrPanel;
    javax.swing.JCheckBox selectDistinctCheckBox;
    protected javax.swing.JPanel singleRowViewContainterPanel;
    private javax.swing.JPanel singleRowViewScrollContentPanel;
    javax.swing.JScrollPane singleRowViewScrollPane;
    protected javax.swing.JPanel singleRowViewScrollPaneContainer;
    public javax.swing.JCheckBox sortColumnsCheckBox;
    private javax.swing.JLabel sortColumnsLabel;
    public javax.swing.JPanel sortColumnsPanel;
    private javax.swing.JLabel sqlLabel1;
    javax.swing.JPanel sqlPanel;
    protected javax.swing.JPanel statusPanel;
    public javax.swing.JLabel statusStrutLabel;
    private javax.swing.JPanel tablePanel;
    private javax.swing.JLabel whereLabel;
    // End of variables declaration//GEN-END:variables

	JPanel thumbnail;
	private DBConditionEditor andConditionEditor;
	private ImageIcon conditionEditorIcon;
	{
		// load images
		conditionEditorIcon = UIUtil.readImage("/edit.png");
	}

	/**
	 * Cancels the current load job.
	 *
	 * @param propagate if {@code true}, also cancels load jobs of all child browsers
	 */
	public void cancelLoadJob(boolean propagate) {
		LoadJob cLoadJob;
		synchronized (this) {
			cLoadJob = currentLoadJob;
		}
		if (cLoadJob != null) {
			cLoadJob.cancel();
		}
		if (propagate) {
			for (RowBrowser child: getChildBrowsers()) {
				child.browserContentPane.cancelLoadJob(propagate);
			}
		}
	}

	protected void updateMode(String mode, String cause) {
		String suffix;
		if (cause != null) {
			suffix = cause;
		} else {
			suffix = "";
		}
		loadingCauseLabel.setVisible(false);
		loadingTitelPanel.setMinimumSize(new Dimension(0, 0));
		loadingTitelPanel.setVisible(false);
		if ("table".equals(mode)) {
			loadingPanel.setVisible(false);
			rowsTable.setEnabled(true);
		} else if ("loading".equals(mode)) {
			mode = "table";
			loadingPanel.setVisible(true);
			loadingLabel.setText("loading...");
			loadingCauseLabel.setText(suffix);
			loadingCauseLabel.setVisible(true);
			cancelLoadButton.setVisible(true);
			rowsTable.setEnabled(false);
			if (rowsTable.isShowing()) {
				loadingTitelPanel.setMinimumSize(new Dimension(0, rowsTable.getTableHeader().getHeight()));
				loadingTitelPanel.setVisible(true);
			}
		} else if ("pending".equals(mode)) {
			mode = "table";
			loadingPanel.setVisible(true);
			loadingLabel.setText("pending...");
			cancelLoadButton.setVisible(false);
			rowsTable.setEnabled(false);
		} else if ("updating".equals(mode)) {
			mode = "table";
			loadingPanel.setVisible(true);
			loadingLabel.setText("updating...");
			cancelLoadButton.setVisible(true);
			rowsTable.setEnabled(false);
		}
		loadingTitelPanel.setPreferredSize(loadingTitelPanel.getMinimumSize());
		errorDetailsButton.setVisible(false);
		((CardLayout) cardPanel.getLayout()).show(cardPanel, mode);
	}

	/**
	 * Creates new row. Fills in foreign key.
	 *
	 * @param parents rows holding the primary key
	 * @param table the table of the new row
	 * @return new row of table
	 */
	private List<Row> createNewRow(List<Row> parents, Table table, Association association) {
		List<Row> children = new ArrayList<Row>();
		try {
			if (parents != null && association != null && !association.isInsertDestinationBeforeSource()) {
				for (Row par: parents) {
					Map<Column, Column> sToDMap = association.createSourceToDestinationKeyMapping();
					if (!sToDMap.isEmpty()) {
						Row row = new Row("", null, new Object[association.destination.getColumns().size()]);
						for (Map.Entry<Column, Column> e: sToDMap.entrySet()) {
							int iS = -1;
							for (int i = 0; i < table.getColumns().size(); ++i) {
								if (Quoting.equalsIgnoreQuotingAndCase(e.getKey().name, table.getColumns().get(i).name)) {
									iS = i;
									break;
								}
							}
							int iD = -1;
							for (int i = 0; i < association.destination.getColumns().size(); ++i) {
								if (Quoting.equalsIgnoreQuotingAndCase(e.getValue().name, association.destination.getColumns().get(i).name)) {
									iD = i;
									break;
								}
							}
							if (iS >= 0 && iD >= 0) {
								row.values[iD] = par.values[iS];
							} else {
								break;
							}
						}
						children.add(row);
					}
				}
			}
		} catch (Exception e) {
			e.printStackTrace();
		}
		return children;
	}

	protected WhereConditionEditorPanel getWhereConditionEditorPanel(RowBrowser rowBrowser) {
		return null;
	}

	protected abstract RowBrowser navigateTo(Association association, List<Row> pRows);
	protected void findPathTo(Table table) {}

	protected abstract void onContentChange(List<Row> rows, boolean reloadChildren);
	protected void onConditionChange(String cond) {
	}
	protected void onContentCellEditorCreated(BrowserContentCellEditor cellEditor) {
	}
	protected void openConditionEditor(Point location, int column, Runnable onClose) {
	}

	protected abstract void onRedraw();
	protected abstract void onHide();
	protected abstract void forceRepaint();

	protected abstract void beforeReload();
	protected void afterReload() {}

	protected abstract QueryBuilderDialog.Relationship createQBRelations(boolean withParents);
	protected abstract List<QueryBuilderDialog.Relationship> createQBChildrenRelations(RowBrowser tabu, boolean all);

	protected abstract void addRowToRowLink(Row pRow, Row exRow);

	protected abstract JFrame getOwner();

	protected abstract void findClosure(Row row);
	protected Object getMonitorForFindClosure() {
		return "";
	}
	protected void findTempClosure(Row row) {}
	protected abstract void findClosure(Row row, Set<Pair<BrowserContentPane, Row>> closure, boolean forward, FindClosureContext findClosureContext);

	protected abstract QueryBuilderDialog getQueryBuilderDialog();

	protected abstract void openSchemaMappingDialog();
	protected abstract void openSchemaAnalyzer();
	protected abstract DbConnectionDialog getDbConnectionDialog();
	protected abstract double getLayoutFactor();
	protected abstract List<RowBrowser> getChildBrowsers();
	protected abstract RowBrowser getParentBrowser();
	protected abstract List<RowBrowser> getTableBrowser();
	protected abstract void unhide();
	protected abstract void close();
	protected abstract void showInNewWindow();
	protected abstract void appendLayout();
	protected abstract void adjustClosure(BrowserContentPane tabu, BrowserContentPane thisOne);
	protected abstract void reloadDataModel() throws Exception;
	protected void loadScriptFile(String fileName) {
	}
	protected abstract MetaDataSource getMetaDataSource();
	protected abstract void deselectChildrenIfNeededWithoutReload();
	protected abstract int getReloadLimit();
	protected abstract void setReloadLimit(int limit);
	protected double getAnimationFactor() {
		return 1f;
	}
	protected void updateHAlignedPath() {
	}
	
	private boolean fullTextSearchPanelWasOpened = false;

	void onMaximumPropertyChange(boolean maximum) {
		if (maximum) {
			fullTextSearchPanelWasOpened = fullTextSearchPanel.openSilently();
		} else {
			if (fullTextSearchPanelWasOpened && fullTextSearchPanel.isSilent()) {
				fullTextSearchPanel.close();
			}
		}
	}

	protected Integer ownLimit = null;
	/**
	 * <code>true</code> if {@link #ownLimit} has been chosen by the user in the row count drop-down.
	 * Then it applies even if it is lower than the global limit; a limit only raised automatically
	 * or restored from a session gives way to a higher global limit.
	 */
	protected boolean ownLimitChosen = false;

	/**
	 * Returns the effective reload limit for this pane, taking into account any pane-specific override.
	 *
	 * @return the reload limit
	 */
	public int getOwnReloadLimit() {
		if (ownLimit != null && (ownLimitChosen || ownLimit > getReloadLimit())) {
			return ownLimit;
		}
		return getReloadLimit();
	}

	protected void setOwnReloadLimit(int limit) {
		ownLimit = limit;
		ownLimitChosen = true;
		reloadRows();
	}

	protected void changeAssociation(Association association) {
	}
	protected void changeColumnOrder(Table table) {
	}
	protected void onLayoutChanged() {
	}
	/**
	 * Arranges the desktop for browsers opened with the arranging suppressed, if the one which
	 * would have done it has not been opened (e.g. because the opening has been cancelled).
	 */
	protected void catchUpLayout() {
	}
	/**
	 * Starts a group of desktop modifications which Back/Forward treat as one step,
	 * see {@link DesktopUndoManager#beginGroup()}.
	 */
	protected void beginUndoGroup() {
	}
	/**
	 * Ends a group started with {@link #beginUndoGroup()}.
	 */
	protected void endUndoGroup() {
	}
	protected void rebase() {
	}
	protected RowBrowser copy(RowBrowser tableBrowser, Association association, Row parentRow, RowBrowser childToIgnore, boolean newParent) {
		return null;
	}
	protected RowBrowser getRowBrowser() {
		return null;
	}
	protected boolean shouldShowLoadErrors() {
		return true;
	}

	protected abstract PriorityBlockingQueue<RunnableWithPriority> getRunnableQueue();

	/**
	 * Collect layout of tables in a extraction model.
	 *
	 * @param positions to put positions into
	 */
	protected abstract void collectPositions(Map<String, Map<String, double[]>> positions);

	/**
	 * Delivers the cell's already-cached content (CLOB snippet, {@link BinValue}
	 * bytes) with a notice, or reports the value as unavailable when nothing is
	 * cached.
	 */
	private void deliverCachedOrUnavailable(Object cached, String tableName, String columnName,
			String notice, String reason, LobRetrievalCallback callback) {
		LobContent fallback = LobContentSupport.fromCellValue(cached, tableName, columnName, notice);
		if (fallback != null) {
			callback.onSuccess(fallback);
		} else {
			callback.onUnavailable(reason);
		}
	}

	/**
	 * Re-reads the full content of one LOB cell from the database, off the EDT,
	 * and delivers it to the callback on the EDT. Large values are streamed to a
	 * temporary file. The primary key used to identify the row is taken from the
	 * LOB column's source table ({@link #getResultSetTypeForColumn}), so this also
	 * works for SQL-console results whose underlying table and PK were resolved by
	 * {@code QueryTypeAnalyser}. If no primary key is available, no database access
	 * happens; instead the cached preview is delivered with a notice, or the value
	 * is reported as unavailable. The retrieval can be cancelled with the
	 * load-cancel button.
	 *
	 * @param row              the row
	 * @param columnModelIndex index into {@code row.values} / the source table's columns
	 * @param callback         receives the result on the EDT
	 */
	/**
	 * Whether a LOB cell's full content can be reloaded from the database - i.e.
	 * whether its source table and a complete primary key are known. When this is
	 * <code>false</code>, {@link #retrieveFullLobContent}/{@link #retrieveLobContentType}/
	 * {@link #retrieveLobImagePreview} degrade gracefully (a "cannot reload"
	 * notice, or <code>null</code>) - but a "View" button should be shown disabled
	 * up front instead of looking clickable (e.g. for a SQL-console result whose
	 * primary key couldn't be resolved).
	 *
	 * @param row              the row
	 * @param columnModelIndex index into {@code row.values} / the source table's columns
	 */
	public boolean isLobReloadable(Row row, int columnModelIndex) {
		Table type = getResultSetTypeForColumn(columnModelIndex);
		return row != null
				&& type != null
				&& !(type instanceof SqlStatementTable)
				&& type.primaryKey != null
				&& !rowIdSupport.getPrimaryKey(type, session).getColumns().isEmpty()
				&& isPKComplete(type, row);
	}

	public void retrieveFullLobContent(final Row row, final int columnModelIndex, final LobRetrievalCallback callback) {
		final Object cached = (row != null && columnModelIndex >= 0 && columnModelIndex < row.values.length)
				? row.values[columnModelIndex] : null;

		// Source table of the LOB column: for the normal browser this is our own table;
		// for a SQL-console result it is the underlying table QueryTypeAnalyser resolved.
		final Table type = getResultSetTypeForColumn(columnModelIndex);

		String tn = null;
		String cn = null;
		if (type != null) {
			// type.getName() may be null for a SqlStatementTable / artificial result table;
			// getUnqualifiedName() would NPE on that, so guard it. Names are only used for
			// the export file name, so null is harmless (LobFilenames falls back to "lob").
			if (type.getName() != null) {
				tn = Quoting.staticUnquote(type.getUnqualifiedName());
			}
			List<Column> typeColumns = type.getColumns();
			if (typeColumns != null && columnModelIndex >= 0 && columnModelIndex < typeColumns.size()
					&& typeColumns.get(columnModelIndex) != null && typeColumns.get(columnModelIndex).name != null) {
				cn = Quoting.staticUnquote(typeColumns.get(columnModelIndex).name);
			}
		}
		final String tableName = tn;
		final String columnName = cn;

		final String noKeyNotice = "Full content cannot be reloaded (no primary key available for this result); showing the cached preview only.";
		final String noKeyReason = "The full content of this value cannot be reloaded because no primary key is available for this result.\n\n"
				+ "Browse the table directly (so its primary key is known) to view or export the value.";

		boolean hasKey = isLobReloadable(row, columnModelIndex);

		if (!hasKey) {
			deliverCachedOrUnavailable(cached, tableName, columnName, noKeyNotice, noKeyReason, callback);
			return;
		}

		// For a SQL-console result the row's rowId is only a sequence number; synthesize
		// the primary-key predicate from the source table (exactly as in-place editing does).
		Row keyRow = row;
		if (resultSetType != null || keyRow.rowId == null || keyRow.rowId.isEmpty()) {
			keyRow = createRowWithNewID(row, type);
		}
		if (keyRow.rowId == null || keyRow.rowId.isEmpty()) {
			deliverCachedOrUnavailable(cached, tableName, columnName, noKeyNotice, noKeyReason, callback);
			return;
		}

		final String sql;
		try {
			sql = SQLDMLBuilder.buildSingleColumnSelect(type, keyRow, columnModelIndex, session);
		} catch (RuntimeException e) {
			callback.onError(e);
			return;
		}
		if (sql == null) {
			callback.onUnavailable("Cannot build a query to reload this value.");
			return;
		}

		getRunnableQueue().add(new RunnableWithPriority() {
			@Override
			public int getPriority() {
				return 100;
			}

			@Override
			public void run() {
				final Object context = new Object();
				final ActionListener listener = new ActionListener() {
					@Override
					public void actionPerformed(ActionEvent e) {
						CancellationHandler.cancelSilently(context);
					}
				};
				cancelLoadButton.addActionListener(listener);
				final LobContent[] result = new LobContent[1];
				try {
					AbstractResultSetReader reader = new AbstractResultSetReader() {
						@Override
						public void readCurrentRow(ResultSet resultSet) throws SQLException {
							CellContentConverter ccc = getCellContentConverter(resultSet, session, session.dbms);
							Object obj = ccc.getObject(resultSet, 1);
							if (obj == null || resultSet.wasNull()) {
								result[0] = null;
								return;
							}
							try {
								result[0] = LobReader.read(obj, context, tableName, columnName);
							} catch (IOException ioe) {
								throw new SQLException(ioe);
							}
						}
					};
					session.executeQuery(sql, reader, null, context, 1);
					final LobContent content = result[0];
					UIUtil.invokeLater(new Runnable() {
						@Override
						public void run() {
							if (content != null) {
								callback.onSuccess(content);
							} else {
								deliverCachedOrUnavailable(cached, tableName, columnName,
									"The value could not be reloaded (the row may have changed or been removed); showing the cached preview only.",
									"The value could not be reloaded from the database — no matching row was found (the row may have been changed or removed).",
									callback);
							}
						}
					});
				} catch (CancellationException ce) {
					UIUtil.invokeLater(new Runnable() {
						@Override
						public void run() {
							callback.onCancelled();
						}
					});
				} catch (final Throwable t) {
					UIUtil.invokeLater(new Runnable() {
						@Override
						public void run() {
							callback.onError(t);
						}
					});
				} finally {
					cancelLoadButton.removeActionListener(listener);
					CancellationHandler.reset(context);
				}
			}
		});
	}

	/**
	 * Re-reads just the leading bytes of one LOB cell from the database, off the
	 * EDT, guesses its {@link LobContentType} and delivers it to the callback on
	 * the EDT. Only enough content for the type guess is read (see
	 * {@link LobReader#detectType}). Mirrors {@link #retrieveFullLobContent} but
	 * is cheap and used for the inline type hint. Delivers <code>null</code> when
	 * the type cannot be determined (no primary key, no row, read error). The
	 * given <code>context</code> can be cancelled by the caller (e.g. when the
	 * details view is closed) via {@link CancellationHandler#cancel(Object)}.
	 *
	 * @param row              the row
	 * @param columnModelIndex index into {@code row.values} / the source table's columns
	 * @param context          cancellation context
	 * @param onResult         receives the guessed type (or <code>null</code>) on the EDT
	 */
	public void retrieveLobContentType(final Row row, final int columnModelIndex, final Object context,
			final java.util.function.Consumer<LobContentType> onResult) {
		retrieveLobContentType(row, columnModelIndex, context, 100, onResult);
	}

	/**
	 * Lower priority given to a purely passive/background LOB scan (e.g. the main
	 * data browser table opportunistically guessing the type of visible BLOB
	 * placeholders). Such scans run on {@link Desktop#lobScanQueue} - one fixed
	 * worker, only while no regular work is pending - and, within that queue,
	 * after interactive requests (priority 100, e.g. from a details view).
	 */
	private static final int LOB_BACKGROUND_SCAN_PRIORITY = 1;

	/**
	 * Square size (in pixels) of the thumbnail fetched for a BLOB "View" button's
	 * icon once its guessed type is an image - small, since it replaces a
	 * button icon, not a preview.
	 */
	private static final int BLOB_BUTTON_ICON_SIZE = 20;

	/**
	 * Tooltip shown on a disabled "View" button (see {@link #isLobReloadable(Row, int)}).
	 */
	private static final String LOB_NOT_RELOADABLE_TOOLTIP = "Full content cannot be reloaded (no primary key available for this result).";

	/**
	 * Same as {@link #retrieveLobContentType(Row, int, Object, java.util.function.Consumer)},
	 * with an explicit priority. Runs on {@link Desktop#lobScanQueue}, which is
	 * served only by one fixed worker ("PQueue-Worker-1") and only while
	 * {@link Desktop#runnableQueue} is empty - so this scan never delays interactive
	 * row-loading/LOB-viewing work and uses no connection beyond that worker's own.
	 *
	 * @param row              the row
	 * @param columnModelIndex index into {@code row.values} / the source table's columns
	 * @param context          cancellation context
	 * @param priority         order within {@link Desktop#lobScanQueue} (higher first),
	 *                         e.g. {@link #LOB_BACKGROUND_SCAN_PRIORITY} for passive scans
	 * @param onResult         receives the guessed type (or <code>null</code>) on the EDT
	 */
	public void retrieveLobContentType(final Row row, final int columnModelIndex, final Object context,
			final int priority, final java.util.function.Consumer<LobContentType> onResult) {
		retrieveLobContentType(row, columnModelIndex, context, priority, onResult, null);
	}

	/**
	 * Same as {@link #retrieveLobContentType(Row, int, Object, java.util.function.Consumer)},
	 * but reports a scan that ended without a result to <code>onNoResult</code>
	 * (on the EDT) instead of <code>onResult</code>: with <code>true</code> if it
	 * was cancelled (e.g. the table was reloaded while the scan was still queued),
	 * <code>false</code> if it failed (e.g. a timeout on a slow database). This
	 * lets a caller that only scans once per cell (the main table renderer) retry
	 * instead of keeping the placeholder untyped for good. With
	 * <code>onNoResult == null</code>, a failure delivers <code>null</code> to
	 * <code>onResult</code> and a cancellation delivers nothing.
	 */
	private void retrieveLobContentType(final Row row, final int columnModelIndex, final Object context,
			final int priority, final java.util.function.Consumer<LobContentType> onResult,
			final java.util.function.Consumer<Boolean> onNoResult) {
		final Table type = getResultSetTypeForColumn(columnModelIndex);

		boolean hasKey = isLobReloadable(row, columnModelIndex);
		if (!hasKey) {
			onResult.accept(null);
			return;
		}

		Row keyRow = row;
		if (resultSetType != null || keyRow.rowId == null || keyRow.rowId.isEmpty()) {
			keyRow = createRowWithNewID(row, type);
		}
		if (keyRow.rowId == null || keyRow.rowId.isEmpty()) {
			onResult.accept(null);
			return;
		}

		final String sql;
		try {
			sql = SQLDMLBuilder.buildSingleColumnSelect(type, keyRow, columnModelIndex, session);
		} catch (RuntimeException e) {
			onResult.accept(null);
			return;
		}
		if (sql == null) {
			onResult.accept(null);
			return;
		}

		// Desktop.lobScanQueue: one fixed PQueue worker, only while no regular work is
		// pending - decouples this passive scan traffic from interactive work.
		Desktop.lobScanQueue.add(new RunnableWithPriority() {
			@Override
			public int getPriority() {
				return priority;
			}

			@Override
			public void run() {
				final LobContentType[] result = new LobContentType[1];
				try {
					AbstractResultSetReader reader = new AbstractResultSetReader() {
						@Override
						public void readCurrentRow(ResultSet resultSet) throws SQLException {
							CellContentConverter ccc = getCellContentConverter(resultSet, session, session.dbms);
							Object obj = ccc.getObject(resultSet, 1);
							if (obj == null || resultSet.wasNull()) {
								result[0] = null;
								return;
							}
							try {
								result[0] = LobReader.detectType(obj, context, LobContent.HEAD_SIZE);
							} catch (IOException ioe) {
								throw new SQLException(ioe);
							}
						}
					};
					session.executeQuery(sql, reader, null, context, 1);
					final LobContentType t = result[0];
					UIUtil.invokeLater(new Runnable() {
						@Override
						public void run() {
							onResult.accept(t);
						}
					});
				} catch (CancellationException ce) {
					// cancelled (e.g. details view closed): no update
					deliverNoResult(onNoResult, true);
				} catch (final Throwable th) {
					if (onNoResult != null) {
						deliverNoResult(onNoResult, false);
					} else {
						UIUtil.invokeLater(new Runnable() {
							@Override
							public void run() {
								onResult.accept(null);
							}
						});
					}
				} finally {
					CancellationHandler.reset(context);
				}
			}
		});
	}

	/**
	 * Upper bound on how much of a ZIP archive's (decompressed) content
	 * {@link #retrieveZipSingleEntryType} will read while looking for a second
	 * entry - scanning gives up (delivers <code>null</code>) once this is
	 * exceeded.
	 */
	private static final long ZIP_ENTRY_SCAN_MAX_BYTES = 16L * 1024 * 1024;

	/**
	 * Second-stage scan for a BLOB already guessed to be a {@link LobContentType#ZIP}
	 * archive: re-reads it from the database and streams forward through its
	 * entries (via {@link ZipInputStream}) to determine whether it holds exactly
	 * one file entry and, if so, guesses that entry's own content type from its
	 * leading bytes. Delivers <code>null</code> to <code>onResult</code> (on the
	 * EDT) if the archive holds more than one entry, no entry at all, or reading
	 * it exceeds {@link #ZIP_ENTRY_SCAN_MAX_BYTES} before either can be
	 * determined. Runs on {@link Desktop#lobScanQueue} (see
	 * {@link #retrieveLobContentType(Row, int, Object, int, java.util.function.Consumer)}),
	 * with interactive priority (100).
	 *
	 * @param row              the row
	 * @param columnModelIndex index into {@code row.values} / the source table's columns
	 * @param context          cancellation context
	 * @param onResult         receives the guessed entry type (or <code>null</code>) on the EDT
	 */
	public void retrieveZipSingleEntryType(final Row row, final int columnModelIndex, final Object context,
			final java.util.function.Consumer<LobContentType> onResult) {
		retrieveZipSingleEntryType(row, columnModelIndex, context, 100, onResult, null);
	}

	/**
	 * Same as {@link #retrieveZipSingleEntryType(Row, int, Object, java.util.function.Consumer)},
	 * with an explicit priority within {@link Desktop#lobScanQueue}, reporting a scan
	 * that ended without a result to <code>onNoResult</code>
	 * (see {@link #retrieveLobContentType(Row, int, Object, int, java.util.function.Consumer, java.util.function.Consumer)}).
	 */
	private void retrieveZipSingleEntryType(final Row row, final int columnModelIndex, final Object context,
			final int priority, final java.util.function.Consumer<LobContentType> onResult,
			final java.util.function.Consumer<Boolean> onNoResult) {
		final Table type = getResultSetTypeForColumn(columnModelIndex);

		boolean hasKey = isLobReloadable(row, columnModelIndex);
		if (!hasKey) {
			onResult.accept(null);
			return;
		}

		Row keyRow = row;
		if (resultSetType != null || keyRow.rowId == null || keyRow.rowId.isEmpty()) {
			keyRow = createRowWithNewID(row, type);
		}
		if (keyRow.rowId == null || keyRow.rowId.isEmpty()) {
			onResult.accept(null);
			return;
		}

		final String sql;
		try {
			sql = SQLDMLBuilder.buildSingleColumnSelect(type, keyRow, columnModelIndex, session);
		} catch (RuntimeException e) {
			onResult.accept(null);
			return;
		}
		if (sql == null) {
			onResult.accept(null);
			return;
		}

		// Desktop.lobScanQueue: one fixed PQueue worker, only while no regular work is
		// pending - this scan can read up to ZIP_ENTRY_SCAN_MAX_BYTES and should never
		// compete with interactive work.
		Desktop.lobScanQueue.add(new RunnableWithPriority() {
			@Override
			public int getPriority() {
				return priority;
			}

			@Override
			public void run() {
				final LobContentType[] result = new LobContentType[1];
				try {
					AbstractResultSetReader reader = new AbstractResultSetReader() {
						@Override
						public void readCurrentRow(ResultSet resultSet) throws SQLException {
							CellContentConverter ccc = getCellContentConverter(resultSet, session, session.dbms);
							Object obj = ccc.getObject(resultSet, 1);
							if (obj == null || resultSet.wasNull()) {
								result[0] = null;
								return;
							}
							try {
								result[0] = detectSingleZipEntryType(obj, context);
							} catch (IOException ioe) {
								throw new SQLException(ioe);
							}
						}
					};
					session.executeQuery(sql, reader, null, context, 1);
					final LobContentType t = result[0];
					UIUtil.invokeLater(new Runnable() {
						@Override
						public void run() {
							onResult.accept(t);
						}
					});
				} catch (CancellationException ce) {
					// cancelled (e.g. table reloaded/closed): no update
					deliverNoResult(onNoResult, true);
				} catch (final Throwable th) {
					if (onNoResult != null) {
						deliverNoResult(onNoResult, false);
					} else {
						UIUtil.invokeLater(new Runnable() {
							@Override
							public void run() {
								onResult.accept(null);
							}
						});
					}
				} finally {
					CancellationHandler.reset(context);
				}
			}
		});
	}

	/**
	 * Delivers to <code>onNoResult</code> (if not <code>null</code>), on the EDT,
	 * that a background LOB request ended without a result.
	 *
	 * @param onNoResult receives <code>cancelled</code>, or <code>null</code>
	 * @param cancelled  <code>true</code> if cancelled, <code>false</code> if failed
	 */
	private static void deliverNoResult(final java.util.function.Consumer<Boolean> onNoResult, final boolean cancelled) {
		if (onNoResult == null) {
			return;
		}
		UIUtil.invokeLater(new Runnable() {
			@Override
			public void run() {
				onNoResult.accept(cancelled);
			}
		});
	}

	/**
	 * Opens the given JDBC value ({@link Blob} or {@code byte[]}) as a
	 * {@link ZipInputStream} and streams forward through its entries, looking
	 * for exactly one non-directory entry. Guesses that entry's type from its
	 * leading bytes (mirroring {@link LobReader#detectType}), without ever
	 * holding more than {@link LobContent#HEAD_SIZE} bytes of it in memory.
	 * Gives up (returns <code>null</code>) as soon as a second entry appears, or
	 * once more than {@link #ZIP_ENTRY_SCAN_MAX_BYTES} has been read.
	 * A GZIP stream (magic bytes <code>1F 8B</code>) always holds exactly one
	 * file, so for it only the first {@link LobContent#HEAD_SIZE} decompressed
	 * bytes are read and classified.
	 */
	private static LobContentType detectSingleZipEntryType(Object obj, Object context) throws IOException, SQLException {
		InputStream binaryIn;
		if (obj instanceof Blob) {
			binaryIn = ((Blob) obj).getBinaryStream();
		} else if (obj instanceof byte[]) {
			binaryIn = new java.io.ByteArrayInputStream((byte[]) obj);
		} else {
			return null;
		}
		java.io.BufferedInputStream in = new java.io.BufferedInputStream(binaryIn);
		in.mark(2);
		int magic0 = in.read();
		int magic1 = in.read();
		in.reset();
		if (magic0 == 0x1F && magic1 == 0x8B) {
			try (InputStream gzis = new java.util.zip.GZIPInputStream(in)) {
				byte[] head = new byte[LobContent.HEAD_SIZE];
				int headLen = 0;
				int n;
				while (headLen < head.length && (n = gzis.read(head, headLen, head.length - headLen)) != -1) {
					CancellationHandler.checkForCancellation(context);
					headLen += n;
				}
				if (headLen == 0) {
					return null;
				}
				return LobTypeDetector.detect(headLen == head.length ? head : java.util.Arrays.copyOf(head, headLen), -1);
			}
		}
		try (ZipInputStream zis = new ZipInputStream(in)) {
			ZipEntry entry = nextZipFileEntry(zis);
			if (entry == null) {
				return null;
			}
			byte[] head = new byte[LobContent.HEAD_SIZE];
			int headLen = 0;
			long totalRead = 0;
			byte[] buf = new byte[8192];
			int n;
			while ((n = zis.read(buf)) != -1) {
				CancellationHandler.checkForCancellation(context);
				if (headLen < head.length) {
					int toCopy = Math.min(n, head.length - headLen);
					System.arraycopy(buf, 0, head, headLen, toCopy);
					headLen += toCopy;
				}
				totalRead += n;
				if (totalRead > ZIP_ENTRY_SCAN_MAX_BYTES) {
					return null;
				}
			}
			LobContentType entryType = LobTypeDetector.detect(
					headLen == head.length ? head : java.util.Arrays.copyOf(head, headLen), entry.getSize());
			if (nextZipFileEntry(zis) != null) {
				return null;
			}
			return entryType;
		}
	}

	/**
	 * Advances to (and returns) the next non-directory entry, skipping
	 * directory entries. Returns <code>null</code> once there are no more.
	 */
	private static ZipEntry nextZipFileEntry(ZipInputStream zis) throws IOException {
		ZipEntry entry;
		while ((entry = zis.getNextEntry()) != null) {
			if (!entry.isDirectory()) {
				return entry;
			}
		}
		return null;
	}

	/**
	 * Cancellation contexts of background BLOB-type scans (see {@link #LOB_BACKGROUND_SCAN_PRIORITY})
	 * that are still queued or in flight, so they can be cancelled in bulk when the
	 * table is reloaded or closed (see {@link #cancelPendingLobBackgroundScans()}).
	 */
	private final List<Object> pendingLobBackgroundScanContexts = Collections.synchronizedList(new ArrayList<Object>());

	/**
	 * Set while {@link #adjustRowTableColumnsWidth(LinkedHashMap, LinkedHashMap)}
	 * is measuring preferred column widths - it calls {@link #rowsTable}'s own
	 * cell renderer directly, for rows well beyond what's actually visible, so
	 * new BLOB background scans must not be started from that pass (a cell whose
	 * type/thumbnail/entry-type is already known still renders correctly; only
	 * kicking off new scans is suppressed).
	 */
	private boolean measuringColumnWidths = false;

	/**
	 * Cancels all background BLOB-type scans that are still queued or in flight
	 * (see {@link #pendingLobBackgroundScanContexts}). Called when the table's rows
	 * are reloaded or the browser is closed, so stale scans don't keep querying the
	 * database for rows that no longer matter.
	 */
	private void cancelPendingLobBackgroundScans() {
		synchronized (pendingLobBackgroundScanContexts) {
			for (Object context : pendingLobBackgroundScanContexts) {
				try {
					CancellationHandler.cancelSilently(context);
				} catch (Throwable t) {
					// ignore
				}
			}
			pendingLobBackgroundScanContexts.clear();
		}
	}

	private static ImageIcon blobViewIcon;

	private static ImageIcon loadBlobViewIcon() {
		try {
			return UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/showinnewwindow.png"));
		} catch (Throwable t) {
			return null;
		}
	}

	/**
	 * Whether a guessed {@link LobContentType} is worth showing to the user (as
	 * opposed to a generic "binary data"/"plain text" guess that doesn't tell them
	 * anything more than the placeholder text already does).
	 */
	private static boolean isDisplayableLobType(LobContentType type) {
		return type != null && type != LobContentType.BINARY && type != LobContentType.PLAIN_TEXT;
	}

	/**
	 * Wraps a BLOB placeholder's base label into a composite cell: a "View…"
	 * button replacing the plain <code>&lt;Blob&gt; N bytes</code> text (which is
	 * hidden once the button is built), mirroring the LOB cell UI in
	 * {@link DetailsView} and {@code ColumnsTable}. Built for every BLOB
	 * placeholder cell, not just once a type has been guessed: the button is
	 * labeled with the guessed content type once it's known and "noteworthy" (see
	 * {@link #isDisplayableLobType(LobContentType)}), and with the placeholder's
	 * plain length text ({@link BlobLengthPlaceholder#plainText()}) otherwise (no
	 * type guessed yet, or a non-noteworthy guess like plain binary data). Once the
	 * guessed type is an image, the button's icon becomes a small thumbnail of the
	 * BLOB's own content instead of the generic view icon (see
	 * {@link BlobLengthPlaceholder#getThumbnailIcon()}). If the guessed type is
	 * {@link LobContentType#ZIP} and a second-stage scan later determines it's a
	 * single-file archive, the button switches to that entry's own type instead
	 * (see {@link BlobLengthPlaceholder#getSingleEntryType()} and
	 * {@link #retrieveZipSingleEntryType}).
	 * Clicking anywhere on the composite cell opens the LOB viewer (see the mouse
	 * listener registered on {@link #rowsTable} for the actual click handling -
	 * {@link JTable} cell renderers are painted-only, so the button here cannot
	 * carry its own listener).
	 */
	private JComponent buildBlobViewCell(JLabel base, BlobLengthPlaceholder placeholder, boolean reloadable) {
		if (blobViewIcon == null) {
			blobViewIcon = loadBlobViewIcon();
		}

		JPanel lobPanel = new JPanel(new BorderLayout());
		lobPanel.setOpaque(true);
		lobPanel.setBackground(base.getBackground());
		lobPanel.add(base, BorderLayout.CENTER);
		base.setVisible(false);

		LobContentType type = placeholder.getGuessedType();
		LobContentType singleEntryType = placeholder.getSingleEntryType();
		LobContentType displayType = singleEntryType != null ? singleEntryType : type;
		String buttonText = isDisplayableLobType(displayType) ? displayType.displayName : placeholder.plainText();
		JButton viewButton = new JButton(buttonText);
		ImageIcon icon = placeholder.getThumbnailIcon();
		if (icon == null) {
			icon = blobViewIcon;
		}
		if (icon != null) {
			viewButton.setIcon(icon);
		}
		viewButton.setMargin(new Insets(0, 4, 0, 8));
		viewButton.setEnabled(reloadable);
		String sizeLine = LobViewerPanel.humanSize(placeholder.length, false);
		LobContentType typ = placeholder.getSingleEntryType() != null? placeholder.getSingleEntryType() : placeholder.getGuessedType();
		String tooltip = "<html>" + (typ == null? "" : typ.displayName + " ") + sizeLine
				+ "<br><hr>" + (reloadable ? "Show the content of this value" : LOB_NOT_RELOADABLE_TOOLTIP) + "</html>";
		viewButton.setToolTipText(tooltip);
		// painted only - JTable renderer components are non-interactive; clicks are
		// handled by the mouse listener registered on rowsTable (see blobViewCellAt).
		lobPanel.add(viewButton, BorderLayout.WEST);
		// JTable.getToolTipText(MouseEvent) delegates to the top-level component
		// prepareRenderer() returns (this panel), not to nested children - so the
		// tooltip has to live here too, not just on viewButton, or it never shows.
		lobPanel.setToolTipText(tooltip);

		return lobPanel;
	}

	/**
	 * Hit-tests {@link #rowsTable} at the given point (in {@code rowsTable}'s own
	 * coordinate space) for a BLOB placeholder cell - i.e. one rendered by
	 * {@link #buildBlobViewCell(JLabel, BlobLengthPlaceholder)}. Returns
	 * <code>null</code> if the point isn't over such a cell. Used by the click and
	 * hover listeners registered on {@link #rowsTable} to route clicks to
	 * {@link #openLobViewer(Row, int, java.awt.Component)}.
	 */
	private BlobLengthPlaceholder blobViewCellAt(java.awt.Point p) {
		int viewRow = rowsTable.rowAtPoint(p);
		int viewColumn = rowsTable.columnAtPoint(p);
		if (viewRow < 0 || viewColumn < 0) {
			return null;
		}
		RowSorter<?> sorter = rowsTable.getRowSorter();
		if (sorter == null || viewRow >= sorter.getViewRowCount()) {
			return null;
		}
		int modelRow = sorter.convertRowIndexToModel(viewRow);
		if (modelRow < 0 || modelRow >= rows.size()) {
			return null;
		}
		Row row = rows.get(modelRow);
		if (row == null) {
			return null;
		}
		int modelColumn = rowsTable.convertColumnIndexToModel(viewColumn);
		if (modelColumn < 0 || modelColumn >= row.values.length) {
			return null;
		}
		Object cellContent = row.values[modelColumn];
		if (!(cellContent instanceof BlobLengthPlaceholder)) {
			return null;
		}
		if (!isLobReloadable(row, modelColumn)) {
			return null;
		}
		return (BlobLengthPlaceholder) cellContent;
	}

	/**
	 * Re-reads (or reuses) one LOB cell's content off the EDT, decodes it as an
	 * image if it is an image type, and delivers the {@link java.awt.image.BufferedImage}
	 * (or <code>null</code>) to the callback on the EDT. Used for the inline image
	 * preview in the details view. Materialized values (e.g. {@link BinValue}) are
	 * decoded without a database access; BLOBs are re-read via a PK-based
	 * single-column select (like the content viewer). The given <code>context</code>
	 * can be cancelled by the caller (e.g. when the details view is closed).
	 */
	public void retrieveLobImagePreview(final Row row, final int columnModelIndex, final Object cellValue,
			final int maxWidth, final int maxHeight,
			final Object context, final java.util.function.Consumer<java.awt.image.BufferedImage> onImage) {
		retrieveLobImagePreview(row, columnModelIndex, cellValue, maxWidth, maxHeight, 100, context, onImage);
	}

	/**
	 * Same as {@link #retrieveLobImagePreview(Row, int, Object, int, int, Object, java.util.function.Consumer)},
	 * but with an explicit {@link RunnableWithPriority} priority instead of the
	 * default interactive priority (100). Use {@link #LOB_BACKGROUND_SCAN_PRIORITY}
	 * for passive, non-interactive fetches (e.g. the main table's "View" button icon):
	 * their database re-read runs on {@link Desktop#lobScanQueue} instead.
	 */
	public void retrieveLobImagePreview(final Row row, final int columnModelIndex, final Object cellValue,
			final int maxWidth, final int maxHeight, final int priority,
			final Object context, final java.util.function.Consumer<java.awt.image.BufferedImage> onImage) {
		retrieveLobImagePreview(row, columnModelIndex, cellValue, maxWidth, maxHeight, priority, context, onImage, null);
	}

	/**
	 * Same as {@link #retrieveLobImagePreview(Row, int, Object, int, int, int, Object, java.util.function.Consumer)},
	 * but reports a database re-read that ended without a result to
	 * <code>onNoResult</code> (on the EDT) instead of <code>onImage</code>: with
	 * <code>true</code> if it was cancelled, <code>false</code> if it failed. With
	 * <code>onNoResult == null</code>, a failure delivers <code>null</code> to
	 * <code>onImage</code> and a cancellation delivers nothing.
	 */
	private void retrieveLobImagePreview(final Row row, final int columnModelIndex, final Object cellValue,
			final int maxWidth, final int maxHeight, final int priority,
			final Object context, final java.util.function.Consumer<java.awt.image.BufferedImage> onImage,
			final java.util.function.Consumer<Boolean> onNoResult) {
		final Table type = getResultSetTypeForColumn(columnModelIndex);

		String tn = null;
		String cn = null;
		if (type != null) {
			if (type.getName() != null) {
				tn = Quoting.staticUnquote(type.getUnqualifiedName());
			}
			List<Column> typeColumns = type.getColumns();
			if (typeColumns != null && columnModelIndex >= 0 && columnModelIndex < typeColumns.size()
					&& typeColumns.get(columnModelIndex) != null && typeColumns.get(columnModelIndex).name != null) {
				cn = Quoting.staticUnquote(typeColumns.get(columnModelIndex).name);
			}
		}
		final String tableName = tn;
		final String columnName = cn;

		// 1) already materialized (e.g. BinValue): decode locally, no database access.
		final LobContent local = LobContentSupport.fromCellValue(cellValue, tableName, columnName, null);
		if (local != null && local.hasFullContent() && local.getType().isImage()) {
			getRunnableQueue().add(new RunnableWithPriority() {
				@Override
				public int getPriority() {
					return priority;
				}
				@Override
				public void run() {
					java.awt.image.BufferedImage img = null;
					try {
						img = scaleToFit(local.readImage(LobViewerPanel.IMAGE_MAX), maxWidth, maxHeight);
					} catch (Throwable t) {
						// ignore: no preview
					}
					final java.awt.image.BufferedImage f = img;
					UIUtil.invokeLater(new Runnable() {
						@Override
						public void run() {
							onImage.accept(f);
						}
					});
				}
			});
			return;
		}

		// 2) BLOB: re-read the full content from the database (needs a primary key), then decode.
		boolean hasKey = isLobReloadable(row, columnModelIndex);
		if (!hasKey) {
			onImage.accept(null);
			return;
		}

		Row keyRow = row;
		if (resultSetType != null || keyRow.rowId == null || keyRow.rowId.isEmpty()) {
			keyRow = createRowWithNewID(row, type);
		}
		if (keyRow.rowId == null || keyRow.rowId.isEmpty()) {
			onImage.accept(null);
			return;
		}

		final String sql;
		try {
			sql = SQLDMLBuilder.buildSingleColumnSelect(type, keyRow, columnModelIndex, session);
		} catch (RuntimeException e) {
			onImage.accept(null);
			return;
		}
		if (sql == null) {
			onImage.accept(null);
			return;
		}

		// a passive background fetch (the main table's button thumbnail) goes to
		// Desktop.lobScanQueue (one fixed PQueue worker, only while no regular work is
		// pending); an interactive preview stays on the regular queue.
		final PriorityBlockingQueue<RunnableWithPriority> queue = priority == LOB_BACKGROUND_SCAN_PRIORITY
				? Desktop.lobScanQueue : getRunnableQueue();
		queue.add(new RunnableWithPriority() {
			@Override
			public int getPriority() {
				return priority;
			}

			@Override
			public void run() {
				final java.awt.image.BufferedImage[] result = new java.awt.image.BufferedImage[1];
				try {
					AbstractResultSetReader reader = new AbstractResultSetReader() {
						@Override
						public void readCurrentRow(ResultSet resultSet) throws SQLException {
							CellContentConverter ccc = getCellContentConverter(resultSet, session, session.dbms);
							Object obj = ccc.getObject(resultSet, 1);
							if (obj == null || resultSet.wasNull()) {
								result[0] = null;
								return;
							}
							try {
								LobContent content = LobReader.read(obj, context, tableName, columnName);
								result[0] = scaleToFit(content.readImage(LobViewerPanel.IMAGE_MAX), maxWidth, maxHeight);
							} catch (IOException ioe) {
								throw new SQLException(ioe);
							}
						}
					};
					session.executeQuery(sql, reader, null, context, 1);
					final java.awt.image.BufferedImage img = result[0];
					UIUtil.invokeLater(new Runnable() {
						@Override
						public void run() {
							onImage.accept(img);
						}
					});
				} catch (CancellationException ce) {
					// cancelled (e.g. details view closed): no update
					deliverNoResult(onNoResult, true);
				} catch (final Throwable th) {
					if (onNoResult != null) {
						deliverNoResult(onNoResult, false);
					} else {
						UIUtil.invokeLater(new Runnable() {
							@Override
							public void run() {
								onImage.accept(null);
							}
						});
					}
				} finally {
					CancellationHandler.reset(context);
				}
			}
		});
	}

	/**
	 * Downscales an image to fit within <code>maxW x maxH</code> in a single
	 * bilinear pass (never enlarges). Intended to run off the EDT so a large
	 * source image is never scaled on the event dispatch thread.
	 */
	private static java.awt.image.BufferedImage scaleToFit(java.awt.image.BufferedImage src, int maxW, int maxH) {
		if (src == null) {
			return null;
		}
		int sw = src.getWidth();
		int sh = src.getHeight();
		if (sw <= 0 || sh <= 0) {
			return src;
		}
		double s = Math.min(1.0, Math.min((double) maxW / sw, (double) maxH / sh));
		if (s >= 1.0) {
			return src;
		}
		int w = Math.max(1, (int) Math.round(sw * s));
		int h = Math.max(1, (int) Math.round(sh * s));
		java.awt.image.BufferedImage dst = new java.awt.image.BufferedImage(w, h, java.awt.image.BufferedImage.TYPE_INT_ARGB);
		java.awt.Graphics2D g = dst.createGraphics();
		try {
			g.setRenderingHint(java.awt.RenderingHints.KEY_INTERPOLATION, java.awt.RenderingHints.VALUE_INTERPOLATION_BILINEAR);
			g.setRenderingHint(java.awt.RenderingHints.KEY_RENDERING, java.awt.RenderingHints.VALUE_RENDER_QUALITY);
			g.drawImage(src, 0, 0, w, h, null);
		} finally {
			g.dispose();
		}
		return dst;
	}

	/**
	 * Retrieves the full content of a LOB cell and shows it in the content viewer.
	 */
	public void openLobViewer(Row row, int columnModelIndex, final java.awt.Component viewerParent) {
		if (lobViewerLoading) {
			// still reading the previous one - a second click must not open a second viewer
			return;
		}
		lobViewerLoading = true;
		final java.awt.Component cursorComponent = viewerParent != null ? viewerParent : BrowserContentPane.this;
		UIUtil.setWaitCursor(cursorComponent);
		retrieveFullLobContent(row, columnModelIndex, new LobRetrievalCallback() {
			private void done() {
				lobViewerLoading = false;
				UIUtil.resetWaitCursor(cursorComponent);
			}
			@Override
			public void onSuccess(LobContent content) {
				try {
					LobViewerPanel.showViewer(viewerParent != null ? viewerParent : BrowserContentPane.this, content);
				} finally {
					done();
				}
			}
			@Override
			public void onError(Throwable t) {
				done();
				UIUtil.showException(BrowserContentPane.this, "Error", t);
			}
			@Override
			public void onUnavailable(String reason) {
				done();
				JOptionPane.showMessageDialog(BrowserContentPane.this, reason, "Content not available", JOptionPane.INFORMATION_MESSAGE);
			}
			@Override
			public void onCancelled() {
				done();
			}
		});
	}

	/**
	 * Whether the content of a LOB is being read for the content viewer.
	 */
	private boolean lobViewerLoading = false;

	public void openDetails(int rowIndex, final int x, final int y) {
		final JDialog d = new JDialog(getOwner(), (table instanceof SqlStatementTable)? "" : dataModel.getDisplayName(table), false);
		d.setUndecorated(true);
		final boolean deselect = !currentSelectedRowCondition.equals("")
				&& currentSelectedRowCondition.equals(getAndConditionText())
				&& rows.size() == 1;
		List<Function<DetailsView, DetailsView>> createDetailsViewF = new ArrayList<Function<DetailsView,DetailsView>>();
		DetailsView currentDView[] = new DetailsView[1];
		Function<DetailsView, DetailsView> createDetailsView = oldDv -> {
			DetailsView dv = new DetailsView(rows, rowsTable.getRowCount(), dataModel, table, rowIndex, rowsTable.getRowSorter(), true, getQueryBuilderDialog() != null, rowIdSupport, deselect, alternativeColumnLabels, alternativeColumnLabelsFull, session, browserContentCellEditor, rowsTable.getModel()) {
				@Override
				protected void onRowChanged(int row) {
					setCurrentRowSelectionAndReloadChildrenIfLimitIsExceeded(row, false);
				}
				@Override
				protected void onClose() {
					d.setVisible(false);
					d.dispose();
				}
				@Override
				protected void onSelectRow(Row row) {
					d.setVisible(false);
					if (deselect) {
						andCondition.setSelectedItem("");
					} else {
						List<Row> rowList = new ArrayList<Row>();
						rowList.add(row);
						selectRow(rowList);
					}
				}
				@Override
				protected void waitLoading() {
					int oldState = currentEditState;
					Timer timer = new Timer(100, null);
					timer.setRepeats(false);
					timer.addActionListener(e -> {
						if (!d.isVisible()) {
							timer.stop();
						} else if (oldState != currentEditState) {
							if (rows.size() <= rowIndex) {
								d.setVisible(false);
								d.dispose();
							} else {
								d.getContentPane().removeAll();
								DetailsView v;
								d.getContentPane().add(v = createDetailsViewF.get(0).apply(this));
								v.editModeToggleButton.setSelected(editModeToggleButton.isSelected());
								v.currentRow = -1;
								int newRow = Math.min(v.rows.size() - 1, currentRow);
								v.setCurrentRow(newRow, true);
								v.rowSpinner.setValue(newRow + 1);
								v.revalidate();
								d.repaint();
							}
							timer.stop();
						} else {
							timer.restart();
						}
					});
					timer.start();
				}
				@Override
				protected SQLDMLPanel createSQLDMLPanel(JToggleButton pinButton) {
					if (table == null || table.getName() == null) {
						return null;
					}
					return new SQLDMLPanel("", getSqlConsole(false), session, getMetaDataSource(),
							new Runnable() {
								@Override
								public void run() {
									reloadRows();
									waitLoading();
								}
							},
							new Runnable() {
								@Override
								public void run() {
									getSqlConsole(true);
								}
							},
							d, executionContext) {
						{
							saveButton.setVisible(false);
							closeButton.setVisible(false);
							singleLineCheckBox.setVisible(false);
						}
						protected void doExecute() {
							if (pinButton.isSelected()) {
								super.doExecute();
							} else {
								try {
									pinButton.setSelected(true);
									super.doExecute();
								} finally {
									UIUtil.invokeLater(2, () -> pinButton.setSelected(false));
								}
							}
							waitLoading();
						}
					};
				}
				@Override
				protected boolean isLobViewerSupported() {
					return true;
				}
				@Override
				protected void onOpenLobViewer(Row row, int columnModelIndex, Object cellValue) {
					openLobViewer(row, columnModelIndex, this);
				}
				@Override
				protected void requestLobContentType(Row row, int columnModelIndex, Object cellValue, Object context,
						java.util.function.Consumer<LobContentType> onResult) {
					retrieveLobContentType(row, columnModelIndex, context, onResult);
				}
				@Override
				protected boolean isLobReloadable(Row row, int columnModelIndex) {
					return BrowserContentPane.this.isLobReloadable(row, columnModelIndex);
				}
				@Override
				protected void requestLobImagePreview(Row row, int columnModelIndex, Object cellValue, int maxWidth, int maxHeight, Object context,
						java.util.function.Consumer<java.awt.image.BufferedImage> onImage) {
					retrieveLobImagePreview(row, columnModelIndex, cellValue, maxWidth, maxHeight, context, onImage);
				}
				@Override
				protected void requestZipSingleEntryType(Row row, int columnModelIndex, Object cellValue, Object context,
						java.util.function.Consumer<LobContentType> onResult) {
					retrieveZipSingleEntryType(row, columnModelIndex, context, onResult);
				}
			};
			dv.prepareForNonModalUsage();
			currentDView[0] = dv;
			d.addWindowFocusListener(new WindowFocusListener() {
				@Override
				public void windowLostFocus(WindowEvent e) {
					if (!dv.isPinned() && dv == currentDView[0]) {
						Window opp = e.getOppositeWindow();
						if (opp instanceof JDialog
								&& Boolean.TRUE.equals(((JDialog) opp).getRootPane()
										.getClientProperty(LobViewerPanel.CONTENT_VIEWER_PROPERTY))) {
							// keep the details view open while its content viewer is shown
							return;
						}
						dv.cancelPendingLobTypeRequests();
						d.setVisible(false);
						d.dispose();
					}
				}
				@Override
				public void windowGainedFocus(WindowEvent e) {
				}
			});
			dv.restoreFromOld(oldDv);
			return dv;
		};
		createDetailsViewF.add(createDetailsView);
		DetailsView detailsView = createDetailsView.apply(null);
		d.getContentPane().add(detailsView );
		detailsView.setSortColumns(currentRowsSortedReference == null? sortColumnsCheckBox.isSelected() : currentRowsSortedReference.get());
		d.pack();
		d.setLocation(x - 16, y + 2);
		d.setSize(600, Math.max(152 + 16, d.getHeight()) + 16);
		UIUtil.fit(d);
		Window p = SwingUtilities.getWindowAncestor(rowsTable);
		if (p != null) {
			int maxX = p.getX() + p.getWidth() - d.getWidth() - 8;
			d.setLocation(Math.min(maxX, d.getX()), d.getY());
			int maxY = p.getY() + p.getHeight() - d.getHeight();
			if (maxY < d.getY()) {
				int deltaH = Math.min(d.getY() - maxY, (int) (0.30 * d.getHeight()));
				maxY += deltaH;
				if (maxY < p.getY()) {
					deltaH = p.getY() - maxY;
					maxY = p.getY() + 8;
				}
				d.setSize(d.getWidth(), Math.min(p.getHeight() - 16, d.getHeight() - deltaH));
				d.setLocation(d.getX(), maxY);
			}
		}
		d.addWindowListener(new WindowAdapter() {
			@Override
			public void windowClosed(WindowEvent e) {
				setCurrentRowSelectionAndReloadChildrenIfLimitIsExceeded(-1, false);
				onRedraw();
			}
		});
		UIUtil.invokeLater(() -> d.requestFocus());
		d.setVisible(true);
	}

	public void convertToRoot() {
		association = null;
		parentRows = null;
		rowsClosure.currentClosureRowIDs.clear();
		adjustGui();
		initOnSelectionButton();
		reloadRows();
	}

	public void updateSingleRowDetailsView() {
		if (singleRowDetailsView != null) {
			if (rowsClosure != null && rowsClosure.currentClosureRowIDs != null) {
				if (singleRowDetailsView instanceof ColumnsTable) {
					((ColumnsTable) singleRowDetailsView).updateInClosureState(rows.size() == 1 && rowsClosure.currentClosureRowIDs.contains(new Pair<BrowserContentPane, String>(this, rows.get(0).nonEmptyRowId)));
				}
			}
		}
	}

	private static TableContentViewFilter tableContentViewFilter = TableContentViewFilter.create();

	private Icon dropDownIcon;
	private ImageIcon redDotIcon;
	private ImageIcon blueDotIcon;
	private ImageIcon greenDotIcon;
	private ImageIcon greyDotIcon;
	{
		// load images
		dropDownIcon = UIUtil.readImage("/dropdown.png");
		redDotIcon = UIUtil.readImage("/reddot.gif");
		blueDotIcon = UIUtil.readImage("/bluedot.gif");
		greenDotIcon = UIUtil.readImage("/greendot.gif");
		greyDotIcon = UIUtil.readImage("/greydot.gif");
	}

	public void resetRowsTableContainer() {
		cardPanel.setVisible(true);
	}

	public JComponent getRowsTableContainer() {
		return cardPanel;
	}

	public JTable getRowsTable() {
		return rowsTable;
	}

	public LoadJob newLoadJob(ResultSet resultSet, Integer limit) {
		return new LoadJob(resultSet, limit == null? Integer.MAX_VALUE : limit);
	}

	public boolean isEditMode() {
		return isEditMode;
	}

	private Border initialBorder = null;
	private boolean initialBorderSet = false;

	public void setEditMode(boolean isEditMode) {
		this.isEditMode = isEditMode;
		if (!initialBorderSet) {
			initialBorder = jPanel2.getBorder();
			initialBorderSet = true;
		}
		if (isEditMode) {
			jPanel2.setBorder(BorderFactory.createLineBorder(Colors.Color_255_0_0, 1, true));
		} else {
			jPanel2.setBorder(initialBorder);
		}
	}

	protected String statementForReloading;

	public synchronized void setStatementForReloading(String statementForReloading) {
		this.statementForReloading = statementForReloading;
	}

	/**
	 * Type of result set for in-place editing of query result.
	 */
	private List<Table> resultSetType;

	/**
	 * Sets type of result set for in-place editing of query result.
	 *
	 * @param resultSetType the type
	 */
	public void setResultSetType(List<Table> resultSetType) {
		this.resultSetType = resultSetType;
		pkColumnsConsole.clear();
		fkColumnsConsole.clear();
		if (resultSetType != null) {
			for (Table table: resultSetType) {
				List<Column> columns = rowIdSupport.getColumns(table, session);
				String[] columnNames = new String[columns.size()];
				final Set<String> pkColumnNames = new HashSet<String>();
				if (rowIdSupport.getPrimaryKey(table, session) != null) {
					for (Column pk : rowIdSupport.getPrimaryKey(table, session).getColumns()) {
						pkColumnNames.add(pk.name);
					}
				}
				for (int i = 0; i < columnNames.length; ++i) {
					columnNames[i] = columns.get(i).name;
					if (columnNames[i] == null || "".equals(columnNames[i])) {
						columnNames[i] = " ";
					}
					if (pkColumnNames.contains(columnNames[i])) {
						pkColumnsConsole.add(i);
					}
					if (alternativeColumnLabels != null && i < alternativeColumnLabels.length) {
						if (alternativeColumnLabels[i] != null) {
							columnNames[i] = alternativeColumnLabels[i];
						}
					}
				}

				final Set<String> fkColumnNames = new HashSet<String>();
				for (Association a: table.associations) {
					if (a.isInsertDestinationBeforeSource()) {
						Map<Column, Column> m = a.createSourceToDestinationKeyMapping();
						for (Column fkColumn: m.keySet()) {
							fkColumnNames.add(fkColumn.name);
						}
					}
				}
				if (rowIdSupport.getPrimaryKey(table, session) != null) {
					for (Column pk : rowIdSupport.getPrimaryKey(table, session).getColumns()) {
						pkColumnNames.add(pk.name);
					}
				}
				Set<String> fkColumnNamesNormalized = fkColumnNames.stream().map(Quoting::normalizeIdentifier).collect(Collectors.toSet());
				for (int i = 0; i < columnNames.length; ++i) {
					if (fkColumnNamesNormalized.contains(Quoting.normalizeIdentifier(columnNames[i]))) {
						fkColumnsConsole.add(i);
					}
				}
			}
		}
	}

	/**
	 * Gets a table from {@link #resultSetType} where a given column is defined.
	 *
	 * @param column the column
	 * @return suitable table for column or {@link #table}
	 */
	public Table getResultSetTypeForColumn(int column) {
		if (resultSetType == null) {
			return table;
		}
		if (typePerColumn.containsKey(column)) {
			return typePerColumn.get(column);
		}
		for (Table type: resultSetType) {
			if (type.getColumns().size() > column) {
				Column col = type.getColumns().get(column);
				if (col != null && col.name != null) {
					typePerColumn.put(column, type);
					return type;
				}
			}
		}
		typePerColumn.put(column, table);
		return table;
	}

	private boolean isPKComplete(Table type, Row r) {
		if (type.primaryKey == null) {
			return false;
		}
		int[] indexes = pkColumnIndexes.get(type);
		if (indexes == null) {
			indexes = new int[type.primaryKey.getColumns().size()];
			int ii = 0;
			for (Column pk: type.primaryKey.getColumns()) {
				Integer index = null;
				int i = 0;
				for (Column c: type.getColumns()) {
					if (c.name != null && c.name.equals(pk.name)) {
						index = i;
						break;
					}
					++i;
				}
				if (index == null) {
					return false;
				}
				indexes[ii++] = index;
			}
			pkColumnIndexes.put(type, indexes);
		}
		for (int ii = 0; ii < indexes.length; ++ii) {
			int i = indexes[ii];
			if (i >= r.values.length) {
				return false;
			}
			Object content = r.values[i];
			boolean isNullable = false;
			if (type.primaryKey.getColumns().size() > ii && type.primaryKey.getColumns().get(ii) != null) {
				isNullable = type.primaryKey.getColumns().get(ii).isNullable;
			}
			if ((content == null && !isNullable) || content instanceof TableModelItem && (((TableModelItem) content).value == UIUtil.NULL || ((TableModelItem) content).value == null)) {
				return false;
			}
		}
		return true;
	}

	private static boolean showingLoadErrorNow = false;

	private Map<Integer, Table> typePerColumn = new HashMap<Integer, Table>();
	private Map<Table, int[]> pkColumnIndexes = new HashMap<Table, int[]>();

	private String[] alternativeColumnLabels;

	public void setAlternativeColumnLabels(String[] columnLabels) {
		this.alternativeColumnLabels = columnLabels;
	}

	public String[] getAlternativeColumnLabels() {
		return alternativeColumnLabels;
	}

	private String[] alternativeColumnLabelsFull;

	public void setAlternativeColumnLabelsFull(String[] columnLabelsFull) {
		this.alternativeColumnLabelsFull = columnLabelsFull;
	}

	public String[] getAlternativeColumnLabelsFull() {
		return alternativeColumnLabelsFull;
	}

	private Color[] columnHeaderColors;

	public void setColumnHeaderColors(Color[] columnHeaderColors) {
		this.columnHeaderColors = columnHeaderColors;
	}

	private void selectRow(final List<Row> toSelect) {
		StringBuilder conds = new StringBuilder();
		int numConds = 0;
		boolean append = false;
		for (int i = 0; i < rows.size(); ++i) {
			String rowId = rows.get(i).rowId;
			for (Row r: toSelect) {
				if (!r.rowId.isEmpty()) {
					if (r.rowId.equals(rowId)) {
						int vi = rowsTable.getRowSorter().convertRowIndexToView(i);
						if (vi >= 0) {
							setCurrentRowSelection(vi, append);
							append = true;
						}
						currentRowSelection = -1;
						String cond = SqlUtil.replaceAliases(rowId, "A", "A");
						if (numConds == 1) {
							conds = new StringBuilder("(" + conds + ")");
						}
						if (conds.length() != 0) {
							conds.append(" or ");
						}
						if (numConds > 0) {
							conds.append("(");
						}
						conds.append(cond);
						if (numConds > 0) {
							conds.append(")");
						}
						++numConds;
						break;
					}
				}
			}
		}
		deselectChildrenIfNeededWithoutReload();
//		String currentCond = getAndConditionText().trim();
		String cond = conds.toString();
//		if (currentCond.length() > 0) {
//			cond = "(" + cond + ") and (" + currentCond + ")";
//		}
		if (getQueryBuilderDialog() != null) { // !SQL Console
			andCondition.setSelectedItem(cond);
		} else {
			WhereConditionEditorPanel wcep = getWhereConditionEditorPanel(BrowserContentPane.this.getRowBrowser());
			if (wcep != null) {
				wcep.parseCondition(cond);
			}
		}
	}

	protected void deselectIfNeededWithoutReload() {
		if (rows.size() == 1) {
			String rowId = rows.get(0).rowId;
			if (rowId != null && !rowId.isEmpty()) {
				String cond = SqlUtil.replaceAliases(rowId, "A", "A");
				String currentCond = getAndConditionText().trim();
				if (cond.equals(currentCond)) {
					boolean isSingleRowNotInClosure = false;
					if (rowsClosure != null && rowsClosure.currentClosureRowIDs != null) {
						isSingleRowNotInClosure = !rowsClosure.currentClosureRowIDs.contains(new Pair<BrowserContentPane, String>(this, rowId));
					}
					if (isSingleRowNotInClosure) {
						try {
							suppessReloadOnAndConditionAction = true;
							andCondition.setSelectedItem("");
						} finally {
							suppessReloadOnAndConditionAction = false;
						}
					}
				}
			}
		}
	}

	private static String readCharacterStream(final Reader reader, String length)
			throws IOException {
		final StringBuilder sb = new StringBuilder();
		final BufferedReader br = new BufferedReader(reader);

		int b;
		while(-1 != (b = br.read()))
		{
			sb.append((char)b);
			if (sb.length() > MAXCLOBLENGTH) {
				sb.append("... " + length);
				break;
			}
		}
		br.close();
		return sb.toString();
	}

	private List<Row> sortedAndFiltered(List<Row> rows) {
		RowSorter<? extends TableModel> sorter = rowsTable.getRowSorter();
		if (sorter != null && !rows.isEmpty()) {
			List<Row> result = new ArrayList<Row>();
			for (int i = 0; i < sorter.getViewRowCount(); ++i) {
				result.add(rows.get(sorter.convertRowIndexToModel(i)));
			}
			return result;
		}
		return rows;
	}

	private List<Row> sortedAndFiltered(Set<Row> fsRows, List<Row> allRows) {
		RowSorter<? extends TableModel> sorter = rowsTable.getRowSorter();
		List<Row> result = new ArrayList<Row>();
		if (sorter != null && !fsRows.isEmpty()) {
			for (int i = 0; i < sorter.getViewRowCount(); ++i) {
				Row row = allRows.get(sorter.convertRowIndexToModel(i));
				if (fsRows.contains(row)) {
					result.add(row);
				}
			}
		} else {
			for (int i = 0; i < allRows.size(); ++i) {
				Row row = allRows.get(i);
				if (fsRows.contains(row)) {
					result.add(row);
				}
			}
		}
		return result;
	}

	private void sortChildren() {
		try {
			if (rowsTable.getRowSorter().getSortKeys().isEmpty() && BrowserContentPane.this.getQueryBuilderDialog() != null /* SQL console */) {
				List<SortKey> sk = new ArrayList<SortKey>();
				sk.add(new SortKey(rowsTable.getColumnCount() - 1, SortOrder.ASCENDING));
				rowsTable.getRowSorter().setSortKeys(sk);
				ignoreSortKey = true;
			}
			adjustClosure(null, BrowserContentPane.this);
		} catch (Exception e) {
			// ignore
		}
		((TableRowSorter) rowsTable.getRowSorter()).sort();
		for (RowBrowser ch: getChildBrowsers()) {
			if (ch.browserContentPane != null) {
				ch.browserContentPane.sortChildren();
			}
		}
	}

	private static String readClob(Clob clob) throws SQLException, IOException {
		String length;
		try {
			length = clob.length() > 0? Long.toString(clob.length()) + " chars" : "";
		} catch (Exception e) {
			length = "";
		}
		return readCharacterStream(clob.getCharacterStream(), "<Clob> " + length);
	}

	private static String readSQLXML(SQLXML xml) throws SQLException, IOException {
		return readCharacterStream(xml.getCharacterStream(), "<Xml>");
	}

	public static Object toLobRender(Object object) {
		Object value = null;
		if (object instanceof Blob) {
			try {
				final long length = ((Blob) object).length();
				value = new BlobLengthPlaceholder(length);
			} catch (Exception e) {
				value = new BlobLengthPlaceholder(-1);
			}
		}
		if (object instanceof Clob) {
			try {
				final String content = readClob((Clob) object);
				value = new LobValue() {
					@Override
					public String toString() {
						return content;
					}
				};
			} catch (Exception e) {
				value = new LobValue() {
					@Override
					public String toString() {
						return "<Clob>";
					}
				};e.printStackTrace();
			}
		}
		if (object instanceof SQLXML) {
			try {
				final String content = readSQLXML((SQLXML) object);
				value = new LobValue() {
					@Override
					public String toString() {
						return content;
					}
				};
			} catch (Exception e) {
				value = new LobValue() {
					@Override
					public String toString() {
						return "<XML>";
					}
				};
				e.printStackTrace();
			}
		}
		return value;
	}

	public List<Row> getSelectedRows(Row additionalRow) {
		final List<Row> toSelect = new ArrayList<Row>();
		if (rowsClosure.currentClosureRootID.contains(additionalRow.nonEmptyRowId)) {
			for (Row r: rows) {
				if (!r.nonEmptyRowId.isEmpty() &&
						(rowsClosure.currentClosureRootID.contains(r.nonEmptyRowId) || additionalRow == r)) {
					toSelect.add(r);
				}
			}
		} else {
			toSelect.add(additionalRow);
		}
		return toSelect;
	}

	public String toCondition(List<Row> r) {
		if (r == null) {
			return "";
		}
		StringBuilder sb = new StringBuilder();
		int neCount = 0;
		for (Row row: r) {
			if (row.rowId != null) {
				neCount++;
			}
		}
		for (Row row: r) {
			if (row.rowId != null) {
				if (sb.length() > 0) {
					sb.append(" or ");
				}
				if (neCount > 1) {
					sb.append("(");
				}
				sb.append(row.rowId);
				if (neCount > 1) {
					sb.append(")");
				}
			}
		}
		return sb.toString();
	}

	public Reference<JTable> currentRowsTableReference = null;

	public void setCurrentRowsTable(Reference<JTable> reference) {
		currentRowsTableReference = reference;
	}

	public Reference<Boolean> currentRowsSortedReference = null;

	public void setCurrentRowsSorted(Reference<Boolean> reference) {
		currentRowsSortedReference = reference;
	}

	private StringSearchPanel searchPanel;

	public void findColumns(final int x, final int y, final JTable contextJTable, boolean columnsSorted, Runnable onClose) {
		TableColumnModel columnModel = rowsTable.getColumnModel();
		List<String> columNames = new ArrayList<String>();
		Map<String, Integer> columNamesCount = new HashMap<String, Integer>();
		for (int i = 0; i < columnModel.getColumnCount(); ++i) {
			Object nameObj = columnNameFromColumnModel(columnModel, i);
			if (nameObj != null) {
				String name = nameObj.toString();
				if (columNamesCount.containsKey(name)) {
					columNamesCount.put(name, columNamesCount.get(name) + 1);
				} else {
					columNames.add(name);
					columNamesCount.put(name, 1);
				}
			}
		}
		Collections.sort(columNames, new Comparator<String>() {
			@Override
			public int compare(String o1, String o2) {
				return o1.compareToIgnoreCase(o2);
			}
		});

		final Window owner = SwingUtilities.getWindowAncestor(contextJTable);

		final JComboBox2 combobox = new JComboBox2();
		combobox.setModel(new DefaultComboBoxModel(columNames.toArray()));

		Set<Column> fks = UIUtil.extractForeignKeyColumns(table);
		Map<String, Consumer<JLabel>> renderConsumer;
		renderConsumer = new HashMap<String, Consumer<JLabel>>();
		rowIdSupport.getColumns(table, session, false).forEach(c -> { if (c.name != null) { renderConsumer.put(Quoting.staticUnquote(c.name), label -> label.setIcon(emptyIcon)); }});
		fks.forEach(c -> {
			if (c.name != null) {
				renderConsumer.put(Quoting.staticUnquote(c.name), 
						label -> {
							label.setForeground(UIUtil.FG_FK);
							label.setIcon(emptyIcon);
						}
				);
			}
		});
    	if (table.primaryKey != null) {
			table.primaryKey.getColumns().forEach(c -> {
				if (c.name != null) {
					renderConsumer.put(Quoting.staticUnquote(c.name),
							label -> {
								label.setForeground(UIUtil.FG_PK);
								label.setIcon(constraintPKIcon);
							}
					);
				}
			});
	   	}
    	searchPanel = new StringSearchPanel(null, combobox, null, null, null, new Runnable() {
			@Override
			public void run() {
				Object selected = combobox.getSelectedItem();
				if (selected != null) {
					TableColumnModel columnModel = rowsTable.getColumnModel();
					foundColumn.clear();
					boolean scrolled = false;
					boolean scrollAll = columnsSorted;
					JTable cTable = contextJTable;
					if (singleRowDetailsView instanceof JTable) {
						cTable = (JTable) singleRowDetailsView;
					}
					for (int i = scrollAll? columnModel.getColumnCount() - 1 : 0; i >= 0 && i < columnModel.getColumnCount(); i += scrollAll? -1 : 1) {
						Object name = columnNameFromColumnModel(columnModel, i);
						if (name != null && name.equals(selected)) {
							int mi = i;
							if (!scrolled || scrollAll) {
								if (cTable != null && cTable != rowsTable) {
									Rectangle visibleRect = cTable.getVisibleRect();
									Rectangle cellRect = cTable.getCellRect(mi, 0, true);
									cTable.scrollRectToVisible(
											new Rectangle(
													visibleRect.x + visibleRect.width / 2,
													cellRect.y - 16,
													1, cellRect.height + 2 * 16));
									cTable.repaint();
								} else {
									Rectangle visibleRect = rowsTable.getVisibleRect();
									Rectangle cellRect = rowsTable.getCellRect(0, mi, true);
									rowsTable.scrollRectToVisible(
											new Rectangle(
													cellRect.x - 32, visibleRect.y + visibleRect.height / 2,
													cellRect.width + 64, 1));
									rowsTable.repaint();
								}
								scrolled = true;
							}
							foundColumn.add(columnModel.getColumn(i).getModelIndex());
						}
					}
					if (cTable != null) {
						cTable.repaint();
						Window w = SwingUtilities.getWindowAncestor(cTable);
						if (w != null) {
							w.repaint();
						}
					}
					rowsTable.repaint();
				}
			}
		}, renderConsumer) {
			@Override
			protected Integer preferredWidth() {
				return 260;
			}
			@Override
			protected Integer maxX() {
				if (owner != null) {
					return owner.getX() + owner.getWidth() - preferredWidth() - 8;
				} else {
					return null;
				}
			}
			@Override
			protected Integer maxY(int height) {
				if (owner != null) {
					return owner.getY() + owner.getHeight() - height - 8;
				} else {
					return null;
				}
			}
		};

		searchPanel.setStringCount(columNamesCount);
		searchPanel.setOnClose(onClose);
		searchPanel.find(owner, "Find Column", x, y, true);
	}

	private Object columnNameFromColumnModel(TableColumnModel columnModel, int i) {
		Object value = columnModel.getColumn(i).getHeaderValue();
		if (value != null && value.toString().startsWith("<html>")) {
			String[] ntPair = value.toString().replaceAll("<br>", "\t").replaceAll("<[^>]*>", "").split("\t");
			if (ntPair.length == 2) {
				value = ntPair[0];
			}
			if (ntPair.length == 3) {
				value = ntPair[1];
			}
		}
		return value;
	}

	protected JTextField inplaceEditorTextField = new JTextField();
    protected int inplaceEditorcurrentRow = -1;

	/**
	 * Calculates temporary closure when mouse cursor is on new row.
	 */
	private class TempClosureListener implements MouseListener, MouseMotionListener {
		Row currentRow = null;

		private Row rowAt(Point point) {
			if (rows.size() == 1 && singleRowDetailsView instanceof ColumnsTable) {
				return rows.get(0);
			}
			int ri = rowsTable.rowAtPoint(point);
			if (ri >= 0 && !rows.isEmpty() && rowsTable.getRowSorter().getViewRowCount() > 0) {
				int i = rowsTable.getRowSorter().convertRowIndexToModel(ri);
				if (i >= 0 && i < rows.size()) {
					return rows.get(i);
				}
			}
			return null;
		}

		private void updateClosure(Row row) {
			rowsClosure.tempClosureOrigin = row == null? null : BrowserContentPane.this;
			if (currentRow != row) {
				currentRow = row;
				rowsClosure.tempClosure.clear();
				if (currentRow != null) {
					findTempClosure(currentRow);
					updateHAlignedPath();
				} else {
					List<RowBrowser> tableBrowser = getTableBrowser();
					if (tableBrowser != null) {
						tableBrowser.stream().filter(tb -> tb.internalFrame.isSelected()).findFirst().ifPresent(tb -> tb.browserContentPane.updateHAlignedPath());
					}
				}
				onRedraw();
				AnimationController.activateAnimation(SwingUtilities.getWindowAncestor(BrowserContentPane.this));
			}
		}

		@Override
		public void mouseMoved(MouseEvent e) {
			Row row = null;
			if (e.getSource() == rowsTable) {
				row = rowAt(e.getPoint());
			} else if ((e.getSource() == singleRowViewContainterPanel || e.getSource() == singleRowDetailsView || e.getSource() == inplaceEditorTextField) && rows.size() == 1) {
				row = rows.get(0);
			} else if (e.getComponent() == inplaceEditorTextField) {
				if (inplaceEditorcurrentRow >= 0 && inplaceEditorcurrentRow < rows.size()) {
					row = rows.get(inplaceEditorcurrentRow);
				}
			}
			updateClosure(row);
		}

		@Override
		public void mouseEntered(MouseEvent e) {
			mouseMoved(e);
		}

		@Override
		public void mouseExited(MouseEvent e) {
			updateClosure(null);
		}

		@Override
		public void mouseDragged(MouseEvent e) {
			mouseMoved(e);
		}
		@Override
		public void mouseClicked(MouseEvent e) {
		}
		@Override
		public void mousePressed(MouseEvent e) {
		}
		@Override
		public void mouseReleased(MouseEvent e) {
		}
	}

    private ImageIcon getScaledWarnIcon() {
        if (scaledWarnIcon == null && warnIcon != null) {
            int heigth = getFontMetrics(new JLabel("M").getFont()).getHeight();
            double s = heigth / (double) warnIcon.getIconHeight();
            try {
            	scaledWarnIcon = UIUtil.scaleIcon(warnIcon, s);
            } catch (Exception e) {
            	return null;
            }
        }
        return scaledWarnIcon;
    }

    private SmallButton onButton;
    
	protected void initOnSelectionButton() {
		if (onButton != null) {
			UIUtil.replace(onButton, onLabel);
			onButton = null;
		}
		if (association == null) {
			return;
		}
		
		List<Association> assocs = new ArrayList<Association>();
		for (Association a: association.source.associations) {
			if (a.destination == association.destination) {
				assocs.add(a);
			}
		}
		if (assocs.size() > 1) {
			assocs.sort((a, b) -> a.getUnrestrictedJoinCondition().compareToIgnoreCase(b.getUnrestrictedJoinCondition()));
			onButton = new LightBorderSmallButton(modelIcon, true, 0) {
				private final int MAX_COND_LENGTH = 60;
				@Override
				protected void onClick(MouseEvent e) {
					JPopupMenu popup = new JPopupMenu();
					for (Association a: assocs) {
						String uc = a.getUnrestrictedJoinCondition();
						if (uc.length() > MAX_COND_LENGTH) {
							uc = uc.substring(0, MAX_COND_LENGTH) + "...";
						}
						JMenuItem item = new JMenuItem(uc);
						item.setEnabled(a != association);
						item.setToolTipText(assocToolTip(a.getUnrestrictedJoinCondition(), a));
						item.setIcon(UIUtil.scaleIcon(this, blueDotIcon));
						if (a.isInsertDestinationBeforeSource()) {
							item.setIcon(UIUtil.scaleIcon(this, redDotIcon));
						}
						if (a.isInsertSourceBeforeDestination()) {
							item.setIcon(UIUtil.scaleIcon(this, greenDotIcon));
						}
						if (a.reversalAssociation.isIgnored()) {
							item.setIcon(UIUtil.scaleIcon(this, greyDotIcon));
						}
						item.addActionListener(e2 -> {
							changeAssociation(a);
						});
						popup.add(item);
					}
					if (UIUtil.plaf.isFlat) {
						setBackground(UIUtil.BG_FLATSELECTED);
						setOpaque(true);
						on.setBackground(UIUtil.BG_FLATSELECTED);
						on.setOpaque(true);
						freezed = true;
						popup.addPropertyChangeListener("visible", new PropertyChangeListener() {
							@Override
							public void propertyChange(PropertyChangeEvent evt) {
								if (Boolean.FALSE.equals(evt.getNewValue())) {
									freezed = false;
									onMouseExited();
								}
							}
						});
					}
					UIUtil.showPopup(this, 0, getHeight(), popup);
				}
				protected JComponent getAdditionalFrame() {
					return on;
				}
				
				protected Color getSelectedBackgroundColor() {
					return UIUtil.BG_FLATMOUSEOVER;
				}
			};
			
			JLabel onL = onButton;
			
			onL.setText(" on ");
			onL.setHorizontalAlignment(JLabel.LEFT);
			onL.setHorizontalTextPosition(JLabel.LEFT);
			onL.setToolTipText("Change association to this table");
			UIUtil.replace(onLabel, onL);
		}
	}

	private Point calcSearchColumnPosition(int column) {
		JTableHeader header;
		Point result = new Point();
		header = rowsTable.getTableHeader();
		result.x = header.getHeaderRect(column).x + header.getHeaderRect(column).width - (ready != null? ready.getIconWidth() : 0);
		result.y = ready == null? 4 : (rowsTable.getTableHeader().getHeight() - ready.getIconHeight()) / 2;
		result.x -= 2;
		if (result.y >= 8) {
			result.y = 2;
		}
		switch (UIUtil.plaf) {
			case NATIVE:
				// nothing to do
				break;
			case FLAT:
			case FLATDARK:
				result.y = ready == null? 4 : -(rowsTable.getTableHeader().getHeight() - ready.getIconHeight()) / 2 + 6;
				break;
			case NIMBUS:
				RowSorter<? extends TableModel> rowSorter = rowsTable.getRowSorter();
				boolean withSortIcon = false;
				if (rowSorter != null) {
					int viewColumn = rowsTable.convertColumnIndexToModel(column);
					List<? extends SortKey> sKeys = rowSorter.getSortKeys();
					if (!sKeys.isEmpty()) {
						if (sKeys.get(0).getSortOrder() != SortOrder.UNSORTED && sKeys.get(0).getColumn() == viewColumn) {
							withSortIcon = true;
						}
					}
				}
				if (withSortIcon) {
					result.x -= 12;
				}
				break;
		}
		return result;
	}

	public static class UserAction {
		private final String description;
		private final String tooltip;
		private final Supplier<Boolean> isApplicable;
		private final Runnable action;

		public UserAction(String description, String tooltip, Supplier<Boolean> isApplicable, Runnable action) {
			this.description = description;
			this.tooltip = tooltip;
			this.isApplicable = isApplicable;
			this.action = action;
		}
	}

	private List<UserAction> userActions = new ArrayList<UserAction>();

	public void addUserAction(UserAction userAction) {
		userActions.add(userAction);
	}

	protected Table getWhereClauseEditorBaseTable() {
		return table;
	}

	private int currentEditState;

	public void reset(Session session, DataModel dataModel) {
		this.session = session;
		this.rowIdSupport = new RowIdSupport(dataModel, session.dbms, executionContext);;
		this.rows.clear();
	}

	public void reset(Session session) {
		this.session = session;
		this.rowIdSupport = new RowIdSupport(dataModel, session.dbms, executionContext);;
		this.rows.clear();
	}

	public void destroy() {
		if (rows != null) {
			rows.clear();
		}
		cancelPendingLobBackgroundScans();
		resetRowOriginMembership();
		rowsTable.setModel(new DefaultTableModel());
		if (andConditionEditor != null) {
			andConditionEditor.dispose();
			andConditionEditor = null;
		}
		if (pivotDialog != null) {
			pivotDialog.dispose();
			pivotDialog = null;
		}
	}

	/**
	 * The window with the pivot table of the rows, or <code>null</code>.
	 */
	private JDialog pivotDialog;

	/**
	 * Shows a pivot table of the (loaded) rows in a separate window. It follows the reloads of the rows.
	 */
	private void openPivot() {
		if (pivotDialog != null && pivotDialog.isVisible()) {
			pivotDialog.toFront();
			return;
		}
		JFrame owner = getOwner();
		pivotDialog = new JDialog(owner, "Pivot - " + (table == null ? "" : dataModel.getDisplayName(table)), Dialog.ModalityType.MODELESS);
		pivotDialog.setIconImages(Arrays.asList(PivotIcon.image(16), PivotIcon.image(32)));
		pivotDialog.setDefaultCloseOperation(javax.swing.WindowConstants.DISPOSE_ON_CLOSE);
		SQLConsolePivotPanel pivotPanel = new SQLConsolePivotPanel(rowColumnTypes, this);
		pivotPanel.setAllRowsSource(() -> null, session, null); // no statement to execute again, only the session (for the configuration)
		pivotPanel.setShowRowsTabAction(() -> {
			if (owner != null) {
				owner.toFront();
			}
		});
		Runnable switchToConsole = () -> {
			getSqlConsole(true);
			if (owner != null) {
				owner.toFront();
			}
		};
		JDialog dialog = pivotDialog;
		dialog.getContentPane().add(pivotPanel, BorderLayout.CENTER);
		// the pivot table of the join with the tables of the parent browsers (initially, if there is a parent)
		JCheckBox includeParents = new JCheckBox("Include parent tables");
		includeParents.setToolTipText(association != null
				? "Joins the table with the tables of the parent browsers. The pivot table is then based on all rows of the join."
				: "There are no parent browsers.");
		includeParents.setSelected(association != null);
		includeParents.setEnabled(association != null);
		JPanel northPanel = new JPanel(new java.awt.FlowLayout(java.awt.FlowLayout.LEFT));
		northPanel.add(includeParents);
		// the tables the pivot table is based on
		String ownTable = pivotTablesText(Collections.singletonList(dataModel.getDisplayName(table)));
		JLabel tablesLabel = new JLabel(ownTable);
		northPanel.add(tablesLabel);
		dialog.getContentPane().add(northPanel, BorderLayout.NORTH);
		// the SQL of the pivot table of the loaded rows is based on the path to the root (the rows of all parent rows)
		AtomicReference<String> pathSql = new AtomicReference<>(createPivotPathSql());
		List<String> labels = new ArrayList<>();
		for (Column column: table.getColumns()) {
			labels.add(Quoting.staticUnquote(column.name));
		}
		pivotPanel.setSqlSource(labels, getSqlConsole(false), executionContext, pathSql::get);
		pivotPanel.setSwitchToConsoleAction(switchToConsole);

		AtomicReference<SQLConsolePivotPanel> joinedPivotPanel = new AtomicReference<>();
		AtomicReference<JTable> joinedColumnsTable = new AtomicReference<>();
		AtomicReference<String> joinSql = new AtomicReference<>();
		AtomicBoolean refreshPending = new AtomicBoolean(false);
		java.beans.PropertyChangeListener reloadListener = e -> {
			if (!refreshPending.getAndSet(true)) {
				UIUtil.invokeLater(() -> {
					refreshPending.set(false);
					if (!dialog.isDisplayable()) {
						return;
					}
					pathSql.set(createPivotPathSql());
					if (includeParents.isSelected() && joinedPivotPanel.get() != null) {
						try {
							List<String> tables = new ArrayList<>();
							joinSql.set(createPivotJoinSql(null, false, tables));
							tablesLabel.setText(pivotTablesText(tables));
						} catch (Throwable t) {
							UIUtil.showException(dialog, "Error", t);
							return;
						}
						joinedPivotPanel.get().refresh();
					}
				});
			}
		};
		rowsTable.addPropertyChangeListener("model", reloadListener);
		dialog.addWindowListener(new java.awt.event.WindowAdapter() {
			@Override
			public void windowClosed(java.awt.event.WindowEvent e) {
				rowsTable.removePropertyChangeListener("model", reloadListener);
			}
		});
		Runnable applyIncludeParents = null;
		if (association != null) {
			applyIncludeParents = () -> {
				SQLConsolePivotPanel joined = joinedPivotPanel.get();
				boolean isNew = false;
				if (includeParents.isSelected()) {
					try {
						List<String> columnTables = new ArrayList<>();
						List<String> tables = new ArrayList<>();
						String sql = createPivotJoinSql(columnTables, false, tables);
						joinSql.set(sql);
						tablesLabel.setText(pivotTablesText(tables));
						if (joined == null) {
							joined = createJoinedPivotPanel(sql, columnTables, joinSql::get, joinedColumnsTable, dialog);
							if (joined == null) {
								includeParents.setSelected(false);
								tablesLabel.setText(ownTable);
								return;
							}
							joinedPivotPanel.set(joined);
							isNew = true;
						}
					} catch (Throwable t) {
						UIUtil.showException(dialog, "Error", t);
						includeParents.setSelected(false);
						tablesLabel.setText(ownTable);
						return;
					}
					dialog.getContentPane().remove(pivotPanel);
					dialog.getContentPane().add(joined, BorderLayout.CENTER);
				} else {
					tablesLabel.setText(ownTable);
					if (joined != null) {
						dialog.getContentPane().remove(joined);
						dialog.getContentPane().add(pivotPanel, BorderLayout.CENTER);
					}
				}
				dialog.getContentPane().revalidate();
				dialog.getContentPane().repaint();
				if (includeParents.isSelected()) {
					// in the dialog: the reading of the rows shows a dialog with "Cancel" over it
					SQLConsolePivotPanel finalJoined = joined;
					boolean finalIsNew = isNew;
					UIUtil.invokeLater(() -> {
						if (finalIsNew) {
							finalJoined.setTable(joinedColumnsTable.get());
						} else {
							finalJoined.refresh();
						}
					});
				}
			};
			Runnable apply = applyIncludeParents;
			includeParents.addActionListener(e -> apply.run());
		}
		java.awt.geom.Rectangle2D screen = UIUtil.getScreenBounds();
		pivotDialog.setSize((int) Math.min(1000, screen.getWidth() * 0.8), (int) Math.min(600, screen.getHeight() * 0.8));
		UIUtil.setInitialWindowLocation(pivotDialog, owner, 100, 100);
		UIUtil.fit(pivotDialog);
		pivotDialog.setVisible(true);
		pivotPanel.setTable(rowsTable);
		if (applyIncludeParents != null) {
			UIUtil.invokeLater(applyIncludeParents);
		}
	}

	/**
	 * Saves all rows as shown (columns, order, filter) as CSV file, in the format the user chooses
	 * (see {@link CsvOptionsDialog}).
	 */
	public void saveAsCsv() {
		CsvOptionsDialog.CsvFormat format = CsvOptionsDialog.show(this);
		if (format == null) {
			return;
		}
		String fileName = CsvOptionsDialog.chooseFile(this);
		if (fileName == null) {
			return;
		}
		javax.swing.table.TableColumnModel columnModel = rowsTable.getColumnModel();
		TableModel model = rowsTable.getModel();
		RowSorter<? extends TableModel> sorter = rowsTable.getRowSorter();
		int rowCount = sorter == null ? model.getRowCount() : sorter.getViewRowCount();
		StringBuilder csv = new StringBuilder();
		if (format.header) {
			for (int c = 0; c < columnModel.getColumnCount(); ++c) {
				if (c > 0) {
					csv.append(format.separator);
				}
				String header = String.valueOf(model.getColumnName(columnModel.getColumn(c).getModelIndex()));
				if (header.startsWith("<html>")) {
					Matcher m = Pattern.compile("<b>(.*?)</b>").matcher(header);
					header = UIUtil.fromHTMLFragment(m.find() ? m.group(1) : header.replaceAll("<br>", " ").replaceAll("<[^>]*>", "")).trim();
				}
				csv.append(format.cell(header, true));
			}
			csv.append(format.lineBreak);
		}
		for (int r = 0; r < rowCount; ++r) {
			int modelRow = sorter == null ? r : sorter.convertRowIndexToModel(r);
			for (int c = 0; c < columnModel.getColumnCount(); ++c) {
				if (c > 0) {
					csv.append(format.separator);
				}
				Object value = model.getValueAt(modelRow, columnModel.getColumn(c).getModelIndex());
				if (value instanceof TableModelItem) {
					value = ((TableModelItem) value).value;
				}
				csv.append(format.value(value));
			}
			csv.append(format.lineBreak);
		}
		try {
			format.write(fileName, csv.toString());
		} catch (Throwable t) {
			UIUtil.showException(this, "Error", t);
		}
	}

	/**
	 * Gets the text showing the tables a pivot table is based on (the tables in the color of the tables in the column headers of the SQL Console).
	 */
	private static String pivotTablesText(List<String> tables) {
		return "<html><nobr>" + (tables.size() == 1 ? "Table: " : "Tables: ") + "<font color=" + Colors.HTMLColor_0066ff + ">"
				+ tables.stream().map(t -> UIUtil.toHTMLFragment(t, 0)).collect(Collectors.joining(", ")) + "</font></nobr></html>";
	}

	/**
	 * Creates the query of the rows of the table along the path to the root (joined with the tables of the parent browsers,
	 * with their conditions), selecting the columns of the table only.
	 *
	 * @return the query, or <code>null</code> if it can't be created
	 */
	private String createPivotPathSql() {
		try {
			return createPivotJoinSql(null, true);
		} catch (Throwable t) {
			LogUtil.warn(t);
			return null;
		}
	}

	/**
	 * Creates the query joining the table with the tables of the parent browsers (only the chain of ancestors, no child browsers,
	 * as they would multiply the rows) with the conditions of the browsers.
	 *
	 * @param columnTables if not <code>null</code>, gets the display name of the table of each column selected
	 * @param onlyOwnColumns if <code>true</code>, only the columns of the table are selected, else all columns of all tables
	 * @return the query
	 */
	private String createPivotJoinSql(List<String> columnTables, boolean onlyOwnColumns) {
		return createPivotJoinSql(columnTables, onlyOwnColumns, null);
	}

	/**
	 * Creates the query joining the table with the tables of the parent browsers (only the chain of ancestors, no child browsers,
	 * as they would multiply the rows) with the conditions of the browsers.
	 *
	 * @param columnTables if not <code>null</code>, gets the display name of the table of each column selected
	 * @param onlyOwnColumns if <code>true</code>, only the columns of the table are selected, else all columns of all tables
	 * @param tables if not <code>null</code>, gets the display names of the tables joined (the table, its parent, ...)
	 * @return the query
	 */
	private String createPivotJoinSql(List<String> columnTables, boolean onlyOwnColumns, List<String> tables) {
		QueryBuilderDialog.Relationship root = createQBRelations(true);
		for (QueryBuilderDialog.Relationship r = root; r != null; r = r.originalParent) {
			r.children.clear();
			if (r.originalParent != null) {
				r.children.add(r.originalParent);
			}
			r.selectColumns = !onlyOwnColumns || r == root;
			Table t = r.association == null ? table : r.association.destination;
			if (tables != null) {
				tables.add(dataModel.getDisplayName(t));
			}
			if (columnTables != null && r.selectColumns) {
				for (int i = t.getColumns().size(); i > 0; --i) {
					columnTables.add(dataModel.getDisplayName(t));
				}
			}
		}
		return getQueryBuilderDialog().buildSQL(table, root, dataModel, session, getMetaDataSource());
	}

	/**
	 * Creates the pivot panel of the join with the tables of the parent browsers. It is based on all rows of the join.
	 * The columns and their types are taken from the meta data of the query.
	 *
	 * @param sql the query
	 * @param columnTables the display name of the table of each column selected
	 * @param statement gets the current query
	 * @param columnsTable gets the table (without rows) providing the columns, to be passed to {@link SQLConsolePivotPanel#setTable(JTable)}
	 * @return the panel, or <code>null</code> if cancelled
	 */
	private SQLConsolePivotPanel createJoinedPivotPanel(String sql, List<String> columnTables, Supplier<String> statement, AtomicReference<JTable> columnsTable, JDialog dialog) throws Exception {
		List<String> columnNames = new ArrayList<>();
		List<Integer> columnTypes = new ArrayList<>();
		AtomicReference<java.sql.Statement> runningStatement = new AtomicReference<>();
		try {
			ConcurrentTaskControl.call(dialog, () -> {
				try (java.sql.Statement stmt = session.getConnection().createStatement()) {
					runningStatement.set(stmt);
					stmt.setMaxRows(1);
					try (ResultSet resultSet = stmt.executeQuery(sql)) {
						ResultSetMetaData metaData = resultSet.getMetaData();
						for (int i = 1; i <= metaData.getColumnCount(); ++i) {
							columnNames.add(metaData.getColumnLabel(i));
							columnTypes.add(metaData.getColumnType(i));
						}
					}
				}
				return null;
			}, "Executing statement for the pivot table...", UIUtil.blinkingInfoLabel(null), true);
		} catch (java.util.concurrent.CancellationException e) {
			java.sql.Statement stmt = runningStatement.get();
			if (stmt != null) {
				try {
					stmt.cancel();
				} catch (Throwable t) {
					// ignore
				}
			}
			return null;
		}
		// column headers like in the SQL Console (with the table, so that the pivot table can tell columns of the same name apart)
		Object[] headers = new Object[columnNames.size()];
		boolean withTables = columnTables.size() == columnNames.size();
		for (int i = 0; i < headers.length; ++i) {
			headers[i] = withTables
					? "<html><nobr><font>" + UIUtil.toHTMLFragment(columnTables.get(i), 0) + "</font><br><b>" + UIUtil.toHTMLFragment(columnNames.get(i), 0) + "</b></nobr></html>"
					: columnNames.get(i);
		}
		columnsTable.set(new JTable(new DefaultTableModel(headers, 0)));
		SQLConsolePivotPanel joinedPivotPanel = new SQLConsolePivotPanel(columnTypes, null);
		joinedPivotPanel.setAllRowsSource(statement, session, Runnable::run); // the reading runs in the thread of the dialog with "Cancel"
		joinedPivotPanel.setAllRowsOnly(true);
		joinedPivotPanel.setSqlSource(columnNames, getSqlConsole(false), executionContext);
		joinedPivotPanel.setSwitchToConsoleAction(() -> {
			getSqlConsole(true);
			if (getOwner() != null) {
				getOwner().toFront();
			}
		});
		return joinedPivotPanel;
	}

	@Override
	public void onNewPlaf() {
		initConditionEditor();
	}

	public void toggleEditMode(final Runnable repaint) {
		Boolean oldForceAdjustRows = Desktop.forceAdjustRows;
		try {
			Desktop.forceAdjustRows = null;
			setEditMode(!isEditMode);
			updateTableModel();
			if (repaint != null) {
				UIUtil.invokeLater(repaint);
			}
		} finally {
			Desktop.forceAdjustRows = oldForceAdjustRows;
		}
	}

	protected Set<Integer> filteredColumns;
    private static ImageIcon warnIcon;
    private static ImageIcon blueIcon;
    private static ImageIcon scaledWarnIcon;
    private static ImageIcon findColumnIcon1;
    private static ImageIcon findColumnIconWhereHalf;
    private static ImageIcon findColumnIconWhere;
    private static ImageIcon findColumnIconWhereReady;
    private static ImageIcon findColumnIconWhereReadySelected;
    private static ImageIcon findColumnIconWhereUsedReady;
    private static ImageIcon findColumnIconWhereUsedReadySelected;
    private static ImageIcon runIcon;
    private static ImageIcon findColumnIcon2;
    private static ImageIcon constraintPKIcon;
    private static ImageIcon emptyIcon;
	private static ImageIcon cancelIcon;
	private static ImageIcon sort123Icon;
	private static ImageIcon sortABCIcon;
	private static ImageIcon minimizeIcon;
	private static ImageIcon exportIcon;
	private static ImageIcon subsetIcon;
	private static ImageIcon genSQLIcon;
	private static ImageIcon copyIcon;
	private static ImageIcon ecopyIcon;
	private static ImageIcon detailsIcon;
	private static ImageIcon compareIcon;
	private static ImageIcon selectIcon;
	private static ImageIcon menuIcon;
	private static ImageIcon allDotIcon;
	private static ImageIcon hAlignButtonIcon1;
	private static ImageIcon hAlignButtonIcon2;
	private static ImageIcon findPathIcon;
	private static ImageIcon clearIcon;
	private static ImageIcon modelIcon;
	private static ImageIcon emptyScIcon;

	static {
        // load images
		UIUtil.initScaleAware(() -> {
	        cancelIcon = UIUtil.readImage("/buttoncancel.png");
	        warnIcon = UIUtil.readImage("/wanr.png");
	    	blueIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/bluedot.gif"));
	    	findColumnIconWhereHalf = UIUtil.readImage("/findcolumnWhereHalf.png");
	    	findColumnIconWhere = UIUtil.readImage("/findcolumnWhereReady.png");
	    	findColumnIconWhereReady = UIUtil.readImage("/findcolumnWhereReady.png");
	    	findColumnIconWhereReadySelected = UIUtil.readImage("/findcolumnWhereReadySel.png");
	    	findColumnIconWhereUsedReady = UIUtil.readImage("/findcolumnWhereUReady.png");
	    	findColumnIconWhereUsedReadySelected = UIUtil.readImage("/findcolumnWhereUReadySel.png");
	    	findColumnIcon1 = UIUtil.readImage("/findcolumn.png");
	    	findColumnIcon2 = UIUtil.readImage("/findcolumn2.png");
	    	runIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/run.png"));
	    	constraintPKIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/constraint_pk.png"));
	       	emptyIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/empty.png"));
	       	sort123Icon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/sort123.png"));
	       	sortABCIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/sortabc.png"));
	       	minimizeIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/minimize.png"));
	       	exportIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/export.png"));
	       	subsetIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/subset.png"));
	      	genSQLIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/procedure_32.png"));
	      	copyIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/copy.png"));
	      	ecopyIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/ecopy.png"));
	      	detailsIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/ieditdetails_64.png"));
	      	compareIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/diff.png"), 0.8);
	     	selectIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/select.png"));
	     	menuIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/menu.png"));
	     	allDotIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/alldot.gif"));
	     	double sf = 1.2;
	     	hAlignButtonIcon1 = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/anchor1.png"), sf);
	     	hAlignButtonIcon2 = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/anchor0.png"), sf);
	     	findPathIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/search22.png"));
		    clearIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/clear.png"));
		    modelIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/alldot.gif"), 1.2);
		    emptyScIcon = UIUtil.scaleIcon(new JLabel(""), UIUtil.readImage("/empty.png"), 1.2);
		});
	}

}

// TODO whatabout: selection connection but not data model?
// TODO datamodel-rendering in that dialog:
// TODO render datamodel nodes more recognizable

